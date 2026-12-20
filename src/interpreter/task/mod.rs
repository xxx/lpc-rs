use lpc_rs_core::mangle::Mangle;
use lpc_rs_core::null_mode::NullMode;
mod advance;
mod driver_callback;
pub(crate) use driver_callback::DriverCallbackError;
pub mod apply_function;
mod assign_index;
pub mod eval_loop;
mod handle_call;
mod handle_call_fp;
mod handle_call_other;
mod handle_data;
mod location;
mod replace_range;
pub mod task_template;

#[cfg(test)]
mod clean_up_tests;
#[cfg(test)]
mod tests;

use std::{fmt::Debug, sync::Arc};

use educe::Educe;
pub(crate) use location::{bump_in_location, get_location, set_location};
use lpc_rs_asm::{
    address::Address,
    instruction::{Arg, ArgList, Comparison},
};
use lpc_rs_core::{
    LpcIntInner, RegisterSize,
    register::{Register, RegisterVariant},
};
use lpc_rs_errors::{LpcError, Result, lpc_bug};
use thin_vec::{ThinVec, thin_vec};
use tracing::{error, instrument, trace, warn};

use lpc_rs_utils::{lpc_string::LpcString, string::MAX_STRING_LENGTH};

use crate::interpreter::program::Function;
#[cfg(test)]
use crate::interpreter::stm::RetryStats;
use crate::interpreter::{
    apply::diagnostics,
    call_frame::{CallFrame, FrameReceiver},
    call_origin::CallOrigin,
    call_stack::CallStack,
    function_type::function_address::LocalFunction,
    lpc_int::LpcInt,
    lpc_mapping::LpcMapping,
    lpc_ref::{BYTES_STRING_MIX, LpcRef, NULL},
    process::Process,
    stm::{
        AttemptBody, CommitProtocol, Effect, LiveSnapshot, Transaction, TxnHandle, VarId,
        commit_changeset, flush_effects, start_txn,
    },
    task_context::{Caller, TaskContext},
};

/// A type to track where `catch` calls need to go if there is an error
#[derive(Debug, Clone)]
struct CatchPoint {
    /// The index of the stack frame that contains this `catch`
    frame_index: usize,

    /// The address to jump in the current function, if there is an error
    address: Address,

    /// The register to put the error in, within the above [`StackFrame`]
    register: RegisterVariant,
}

/// One entry argument of a [`TaskSeed`] — a cell minted before the task
/// begins is discarded when the attempt opens its own transaction.
#[derive(Debug, Clone)]
pub enum SeedArg {
    /// A value pushed as-is.
    Value(LpcRef),
    /// A mapping minted into the attempt's transaction at frame build.
    FreshMapping(LpcMapping),
    /// An error record whose nested diagnostic cells are minted for each attempt.
    FreshErrorMapping(Box<crate::interpreter::error_frames::ErrorMapping>),
}

/// The function a [`TaskSeed`] enters.
#[derive(Debug, Clone)]
pub enum SeedEntry {
    /// A connection observation revalidated against each attempt's world.
    Snoop(Arc<crate::interpreter::snooping::Registration>),
    /// Retire a failed observation without entering LPC.
    RetireSnoop(Arc<crate::interpreter::snooping::Registration>),
    /// An idle apply whose eligibility is checked again in each attempt.
    CleanUp,
    /// A function resolved before the task began.
    Function(Function),
    /// Bootstrap initialization that publishes the system-object path.
    SystemInitializer(Function),
    /// A name resolved in each attempt through the object's shadow chain,
    /// so a shadow attached under a concurrent commit is seen on retry.
    Named(String),
    /// A master apply resolved against each attempt.
    Master(String),
    /// A driver-fired pointer whose owner and symbolic simul binding are rechecked.
    Callback {
        function: Function,
        owner: std::sync::Weak<Process>,
        simul: Option<String>,
        local: Option<LocalFunction>,
        name: Option<String>,
        origin: CallOrigin,
        /// Restored on every call-out attempt; other callback origins ignore it.
        call_out_player: Option<std::sync::Weak<Process>>,
    },
}

impl SeedEntry {
    fn origin(&self) -> CallOrigin {
        match self {
            Self::Callback { origin, .. } => *origin,
            _ => CallOrigin::Driver,
        }
    }

    fn name(&self) -> &str {
        match self {
            Self::CleanUp => crate::interpreter::CLEAN_UP,
            Self::Snoop(_) => crate::interpreter::RECEIVE_SNOOP,
            Self::RetireSnoop(_) => "snoop_cleanup",
            Self::Function(function)
            | Self::SystemInitializer(function)
            | Self::Callback { function, .. } => function.name().as_ref(),
            Self::Named(name) | Self::Master(name) => name,
        }
    }
}

/// The inputs needed to (re)start a task's entry call, hoisted out of the
/// `CallStack` so a rejected commit can rebuild the task from scratch.
#[derive(Debug, Clone)]
pub struct TaskSeed {
    pub process: Arc<Process>,
    pub entry: SeedEntry,
    pub args: Vec<SeedArg>,
    /// An initializer run: each attempt claims the marker first and is a
    /// no-op when it is already held.
    pub initializes: bool,
}

impl TaskSeed {
    /// Build the entry [`CallFrame`] for one attempt, running `function` in
    /// `process`. Args go through `push_arg`, never straight into registers
    /// `1..=len` — a captured parameter lives in a cell, and an extra lands
    /// past the locals for `argv`. A [`SeedArg::FreshMapping`] is minted
    /// into `txn` here, once per attempt.
    pub(crate) fn build_call_frame(
        &self,
        process: Arc<Process>,
        function: Function,
        txn: &TxnHandle,
        upvalue_ptrs: Option<&[VarId]>,
    ) -> Result<CallFrame> {
        if !function.is_driver_code() && function.null_mode != txn.null_mode() {
            return Err(LpcError::runtime(
                "compiled function and VM use different NULL_MODE settings",
            ));
        }
        if let Some(i) = function.prototype.first_ref_param() {
            return Err(LpcError::runtime(format!(
                "argument {} of `{}` must be passed by reference",
                i + 1,
                function.name()
            )));
        }

        let image = match &self.entry {
            SeedEntry::Callback {
                local: Some(local), ..
            } => local.retained_image(),
            _ => None,
        };
        let receiver = match image {
            Some(image) => Arc::new(FrameReceiver {
                process,
                image: image.clone(),
            }),
            None => FrameReceiver::new(process, txn),
        };
        if matches!(
            function.name().as_ref(),
            lpc_rs_core::INIT_PROGRAM | lpc_rs_core::INIT_GLOBALS
        ) && txn.null_mode() == NullMode::Distinct
        {
            txn.with(|t| {
                for variable in receiver.image.program.global_variable_info.iter() {
                    let cell = receiver.image.var_id(variable.slot);
                    if t.read(cell).is_none() {
                        t.write(cell, LpcRef::default_for(variable.type_, txn.null_mode()));
                    }
                }
            });
        }
        let count = RegisterSize::try_from(self.args.len())?;
        let mut frame = CallFrame::with_receiver(receiver, function, count, count, upvalue_ptrs);
        frame.initialize_parameters(txn);
        frame.origin = self.entry.origin();
        for (i, arg) in self.args.iter().enumerate() {
            frame.push_arg(txn, i, Self::value_of(arg, txn))?;
        }
        Ok(frame)
    }

    /// The argument values, a fresh mapping minted into `txn`.
    pub(crate) fn arg_values(&self, txn: &TxnHandle) -> Vec<LpcRef> {
        self.args
            .iter()
            .map(|arg| Self::value_of(arg, txn))
            .collect()
    }

    fn value_of(arg: &SeedArg, txn: &TxnHandle) -> LpcRef {
        match arg {
            SeedArg::Value(value) => value.clone(),
            SeedArg::FreshMapping(mapping) => {
                LpcRef::Mapping(txn.with(|t| t.mint_mapping(mapping.clone())))
            }
            SeedArg::FreshErrorMapping(mapping) => mapping.materialize(txn),
        }
    }
}

/// An abstraction to allow for isolated running to completion of a specified
/// function. It represents a single thread of execution
#[derive(Educe, Clone)]
#[educe(Debug)]
pub struct Task<const STACKSIZE: usize> {
    /// The call stack
    pub stack: CallStack<STACKSIZE>,

    /// Stack of [`CatchPoint`]s
    catch_points: ThinVec<CatchPoint>,

    /// Staging for the next `FunctionPtrConst`, filled by `PushPartialArg`.
    partial_args: ThinVec<Option<RegisterVariant>>,

    /// Staging for the next `AConst` or `MapConst`, filled by `PushArrayItem`.
    array_items: ThinVec<RegisterVariant>,

    /// The context of this task; its `txn` is the transaction this task runs in.
    pub context: TaskContext,

    /// True when the handle was adopted from a caller's live attempt: this task
    /// joins it and must never open, re-base, or commit a transaction of
    /// its own. Decided at construction — a top-level task's own attempts
    /// re-base its handle onto a joinable one, so the handle's state can't
    /// be the branch key on retry.
    joins_parent: bool,

    /// The seed for this task's attempts: the function entry each re-run
    /// rebuilds from. `None` for sub-tasks; set by the top-level entry
    /// points.
    seed: Option<TaskSeed>,

    /// The execution allowance shared by all retries of this entry point.
    timeout_ms: Option<u64>,

    /// The most recently popped frame other than the initializer's driver
    /// frame, for testing.
    #[cfg(test)]
    pub popped_frame: Option<CallFrame>,

    /// Store a snapshot of a specific state, for testing
    #[cfg(test)]
    pub snapshots: ThinVec<CallStack<STACKSIZE>>,
}

impl<const STACKSIZE: usize> Task<STACKSIZE> {
    /// Create a new Task
    #[instrument(skip_all)]
    pub fn new(task_context: TaskContext) -> Self {
        // A joinable handle is a caller's live attempt; the empty default is not.
        let joins_parent = task_context.txn().joinable();
        Self {
            stack: CallStack::default(),
            catch_points: thin_vec![],
            partial_args: thin_vec![],
            array_items: ThinVec::with_capacity(10),
            context: task_context,
            joins_parent,
            seed: None,
            timeout_ms: None,

            #[cfg(test)]
            popped_frame: None,

            #[cfg(test)]
            snapshots: thin_vec![],
        }
    }

    /// The chain a task started by the current frame's code is entered with.
    pub(crate) fn chain(&self) -> Result<Arc<Caller>> {
        let Some(top) = self.stack.len().checked_sub(1) else {
            return Err(self.runtime_bug("the chain of an empty stack"));
        };
        Ok(self.stack.chain(top, self.context.callers.clone()))
    }

    /// Rebuild the task to a blank slate for a retry re-run
    fn reset(&mut self) {
        // Cleared, not replaced: the ~3KB boxed stack survives the retry.
        self.stack.clear();
        self.catch_points.clear();
        self.partial_args.clear();
        self.array_items.clear();
        self.context.reset();

        #[cfg(test)]
        {
            self.popped_frame = None;
        }
    }

    /// Initialize a [`Process`] by calling its initializer function, using the
    /// given [`TaskContext`].
    /// It's assumed that the process has already been inserted into the [`ObjectSpace`](crate::interpreter::object_space::ObjectSpace).
    /// The task is returned unevaluated when another transaction already
    /// initialized the process.
    pub async fn initialize_process(context: TaskContext) -> Result<Task<STACKSIZE>> {
        Self::initialize(context, false, &[]).await
    }

    /// Initialize an object with arguments for its `create` hook.
    pub(crate) async fn initialize_process_with_args(
        context: TaskContext,
        args: &[LpcRef],
    ) -> Result<Task<STACKSIZE>> {
        Self::initialize(context, false, args).await
    }

    pub(crate) async fn bootstrap_system_process(context: TaskContext) -> Result<Task<STACKSIZE>> {
        Self::initialize(context, true, &[]).await
    }

    async fn initialize(
        context: TaskContext,
        publish: bool,
        args: &[LpcRef],
    ) -> Result<Task<STACKSIZE>> {
        let Some(initializer) = context.process.program(context.txn()).initializer.clone() else {
            let msg = format!(
                "Init function not found for `{}`. This should never happen.",
                context.process
            );

            error!("{msg}");
            return Err(lpc_bug!("{}", msg));
        };

        let max_execution_time = context.config().max_execution_time;
        let mut task = Task::new(context);
        task.checked_register_count(args.len(), &initializer)?;
        let seed = TaskSeed {
            process: task.context.process().clone(),
            entry: if publish {
                SeedEntry::SystemInitializer(initializer)
            } else {
                SeedEntry::Function(initializer)
            },
            args: args.iter().cloned().map(SeedArg::Value).collect(),
            initializes: true,
        };
        task.timed_eval_seed(seed, max_execution_time).await?;

        Ok(task)
    }

    /// Open a transaction against the current world and run one attempt to
    /// completion. Returns the attempt's
    /// [`LiveSnapshot`], to be released only after the commit reply, or
    /// `None` for a joiner.
    async fn open_attempt(
        &mut self,
        tx: &flume::Sender<CommitProtocol>,
    ) -> Result<Option<LiveSnapshot>> {
        let live = if self.joins_parent {
            None
        } else {
            Some(start_txn(tx).await?)
        };

        if let Some(live) = &live {
            self.context.txn = TxnHandle::new(Transaction::new(live.inner.clone()));
            self.context.clear_commands();
        }

        let seed = self
            .seed
            .clone()
            .expect("top-level attempt has a seed; joiners never open");

        if live.is_some() {
            self.context
                .txn
                .with(|txn| txn.set_origin(&seed.process, seed.entry.name()));
        }

        self.reset();
        // A dequeued timer can lose its owner before initialization, dispatch or a retry.
        if live.is_some()
            && self
                .context
                .call_out_owner
                .as_ref()
                .is_some_and(|owner| !owner.is_live(&self.context.txn))
        {
            return Ok(None);
        }

        self.stack.cleanup_target =
            matches!(seed.entry, SeedEntry::CleanUp).then(|| seed.process.clone());

        if live.is_some() && matches!(seed.entry, SeedEntry::SystemInitializer(_)) {
            let space = self.context.object_space();
            if space.is_system_key(&space.process_key(&seed.process))
                && !seed.process.is_initialized(&self.context.txn)
            {
                self.context.insert_process_transactional(&seed.process);
            }
        }

        // Claimed inside the attempt, so a rejected initialization re-runs
        // instead of staying marked.
        if seed.initializes && !seed.process.claim_init(&self.context.txn) {
            return Ok(live);
        }

        let result = {
            let mut running = RunningTask {
                task: self,
                finished: false,
            };
            let result = running.task.run_entry(&seed).await;
            running.finished = true;
            result
        };
        if let Err(e) = result {
            // A failed run holds nothing the committer needs.
            drop(live);
            return Err(e);
        }

        Ok(live)
    }

    /// Run one attempt from `seed`: its frame pushed — an efun's is the entry
    /// frame it is fired in — and stepped to completion. A named entry that
    /// nothing in the chain defines runs nothing, leaving no result.
    async fn run_entry(&mut self, seed: &TaskSeed) -> Result<()> {
        let (process, function) = match &seed.entry {
            SeedEntry::Snoop(registration) => {
                if registration.is_closed() || !self.context.txn().with(|t| registration.valid(t)) {
                    return Ok(());
                }
                let function =
                    crate::interpreter::snooping::handler(self.context.txn(), &seed.process)?;
                (seed.process.clone(), function)
            }
            SeedEntry::RetireSnoop(registration) => {
                self.context
                    .txn()
                    .with(|t| crate::interpreter::snooping::retire(t, registration));
                return Ok(());
            }
            SeedEntry::CleanUp => {
                let process = &seed.process;
                let interval = self.context.config().clean_up_interval;
                let Some(cleanup) = &process.cleanup else {
                    return Ok(());
                };
                if interval == 0
                    || !self
                        .context
                        .object_space()
                        .lookup(self.context.object_space().process_key(process))
                        .is_some_and(|current| Arc::ptr_eq(&current, process))
                    || !process.is_live(&self.context.txn)
                    || !process.is_initialized(&self.context.txn)
                    || !cleanup.is_idle(std::time::Duration::from_secs(interval))
                    || self
                        .context
                        .txn
                        .with(|txn| txn.read(cleanup.disabled.id))
                        .is_some_and(|value: LpcRef| value != NULL)
                {
                    return Ok(());
                }
                let Some(function) = process
                    .program(&self.context.txn)
                    .unmangled_functions
                    .get(crate::interpreter::CLEAN_UP)
                    .cloned()
                else {
                    return Ok(());
                };
                (process.clone(), function.clone())
            }
            SeedEntry::Function(function) | SeedEntry::SystemInitializer(function) => {
                if !seed.process.is_live(&self.context.txn) {
                    return Err(self.runtime_error("attempted to execute a retired object"));
                }
                let image = seed.process.image(&self.context.txn);
                let function = if image.generation != seed.process.initial_image().generation
                    && !function.is_driver_code()
                {
                    image
                        .program
                        .function(ustr::ustr(&function.prototype.mangle()))
                        .cloned()
                        .ok_or_else(|| {
                            self.runtime_error("entry function was removed by object recompilation")
                        })?
                } else {
                    function.clone()
                };
                (seed.process.clone(), function)
            }
            SeedEntry::Callback {
                function,
                owner,
                simul,
                local,
                name,
                origin,
                call_out_player,
            } => {
                if *origin == CallOrigin::CallOut {
                    let player = call_out_player
                        .as_ref()
                        .and_then(std::sync::Weak::upgrade)
                        .filter(|player| player.is_live(&self.context.txn));
                    self.context.this_player.store(player);
                    self.context.entry_player.store(None);
                }
                if !owner
                    .upgrade()
                    .is_some_and(|owner| owner.is_live(&self.context.txn))
                {
                    return Err(self.runtime_error("callback owner is retired"));
                }
                if let Some(name) = simul {
                    let process = self
                        .context
                        .simul_efuns()
                        .ok_or_else(|| self.runtime_error("no simul-efun object is loaded"))?;
                    let function = process
                        .program(&self.context.txn)
                        .lookup_function(name)
                        .cloned()
                        .ok_or_else(|| {
                            self.runtime_error(format!("unknown simul efun `{name}`"))
                        })?;
                    self.context.process = process.clone();
                    (process, function)
                } else {
                    if !seed.process.is_live(&self.context.txn) {
                        return Err(self.runtime_error("callback target is retired"));
                    }
                    let image = seed.process.image(&self.context.txn);
                    let function = if let Some(local) = local {
                        local.resolve(&image)?
                    } else if let Some(name) = name {
                        let Some(function) = image.program.lookup_function(name) else {
                            self.context.result.set(self.context.txn.nil())?;
                            return Ok(());
                        };
                        function.clone()
                    } else {
                        function.clone()
                    };
                    (seed.process.clone(), function)
                }
            }
            SeedEntry::Master(name) => {
                let Some(master) = self.context.master_object() else {
                    return Ok(());
                };
                let Some(function) = master
                    .program(&self.context.txn)
                    .unmangled_functions
                    .get(name)
                    .cloned()
                else {
                    return Ok(());
                };
                self.context.process = master.clone();
                (master, function)
            }
            SeedEntry::Named(name) => {
                if !seed.process.is_live(&self.context.txn) {
                    return Err(self.runtime_error("attempted to execute a retired object"));
                }
                let Some(found) = Process::apply_entry(&self.context.txn, &seed.process, name)
                else {
                    return Ok(());
                };
                self.context.process = found.0.clone();
                found
            }
        };
        if function.prototype.is_efun() {
            let efun = self.efun_of(&function)?;
            self.refuse_ref_params(efun)?;
            let args = seed.arg_values(&self.context.txn);
            self.push_entry_frame(process.clone(), seed.entry.origin())?;
            self.call_fired_efun(efun, args, process, None).await?;
        } else {
            let cleanup_seed;
            let frame_seed = if matches!(seed.entry, SeedEntry::CleanUp) {
                let references = if process.is_clone() {
                    0
                } else {
                    1 + self.context.txn.with(|txn| {
                        {
                            let image = process.image_in(txn);
                            txn.read_array(image.program.clones.id)
                        }
                        .map_or(0, |clones| clones.len())
                    }) as i64
                };
                cleanup_seed = TaskSeed {
                    args: vec![SeedArg::Value(LpcRef::from(references))],
                    ..seed.clone()
                };
                &cleanup_seed
            } else {
                seed
            };
            let frame = frame_seed.build_call_frame(
                process,
                function,
                &self.context.txn,
                self.context.upvalue_ptrs.as_deref(),
            )?;
            self.stack.push(frame)?;
        }
        self.resume().await?;
        if matches!(seed.entry, SeedEntry::CleanUp)
            && self.result().is_none_or(|value| value == NULL)
            && seed.process.is_live(&self.context.txn)
            && let Some(cleanup) = &seed.process.cleanup
        {
            self.context
                .txn
                .with(|txn| txn.write(cleanup.disabled.id, LpcRef::from(1)));
        }
        Ok(())
    }

    /// Evaluate `f` to completion, or an error; a `timeout_ms` of 0 means
    /// no timeout.
    #[instrument(skip_all)]
    pub async fn timed_eval(
        &mut self,
        f: impl Into<Function>,
        args: &[LpcRef],
        timeout_ms: u64,
    ) -> Result<()> {
        Box::pin(async move {
            let seed = TaskSeed {
                process: self.context.process().clone(),
                entry: SeedEntry::Function(f.into()),
                args: args.iter().cloned().map(SeedArg::Value).collect(),
                initializes: false,
            };
            self.timed_eval_seed(seed, timeout_ms).await
        })
        .await
    }

    /// Run `seed` to completion through the committer's retry loop, or an
    /// error; a `timeout_ms` of 0 means no timeout.
    pub(crate) async fn timed_eval_seed(&mut self, seed: TaskSeed, timeout_ms: u64) -> Result<()> {
        Box::pin(async move {
            let entry = seed.entry.clone();
            let name = entry.name();
            diagnostics::started(
                name,
                &seed.process,
                seed.args.iter().map(|arg| match arg {
                    SeedArg::Value(value) => value.type_name(),
                    SeedArg::FreshMapping(_) | SeedArg::FreshErrorMapping(_) => "mapping",
                }),
            );
            let initializes = seed.initializes;
            self.timeout_ms = (timeout_ms != 0).then_some(timeout_ms);
            self.seed = Some(seed);
            let runner = self.context.global_state.attempt_runner.clone();
            let (res, _) = runner.run(self).await;
            let value = self.result();
            if res.is_err() || value.is_some() || !initializes {
                diagnostics::finished(
                    name,
                    self.context.process(),
                    res.as_ref().map(|()| value.as_ref()),
                );
            }
            res
        })
        .await
    }

    /// Set the state to handle a caught error.
    /// Panics if there aren't actually any catch points.
    #[instrument(skip_all)]
    fn catch_error(&mut self, error: LpcError) -> Result<()> {
        let catch_point = self.catch_points.last().unwrap();
        let result_index = catch_point.register.index();
        let frame_index = catch_point.frame_index;
        let new_pc = catch_point.address;

        // The frames between the error and the catch point's are done; the
        // erroring callee's `r0` is not a result, so this is not a pop.
        self.stack.truncate(frame_index + 1);

        if self.stack.is_empty() {
            return Err(self.runtime_bug("stack is empty after popping to catch point?"));
        }

        // set up the catch point's return value
        let value = LpcString::from(self.catch_message(&error));
        let lpc_ref = value.into();
        set_location(
            &mut self.stack,
            &self.context.txn,
            Register(result_index).as_local(),
            lpc_ref,
        )?;
        let frame = self.stack.current_frame_mut()?;

        // An element's callee threw: the collection call dies here, or the
        // next unrelated return into this frame would resume it.
        frame.pending = None;

        // jump to the corresponding catchend instruction
        frame.set_pc(new_pc);

        Ok(())
    }

    fn catch_message(&self, error: &LpcError) -> String {
        let Some(diagnostic) = error.catch_diagnostic() else {
            return error.to_string();
        };

        // Reserve half the string limit for the mudlib's surrounding error message.
        const LIMIT: usize = MAX_STRING_LENGTH / 2;
        const NOTICE: &str = "\n[diagnostic truncated; full diagnostic in debug log]\n";
        if diagnostic.len() <= LIMIT {
            return diagnostic;
        }

        let mut end = LIMIT - NOTICE.len();
        while !diagnostic.is_char_boundary(end) {
            end -= 1;
        }
        if let Some(boundary) = diagnostic[..end].rfind("\n\n") {
            end = boundary;
        }
        let mut message = diagnostic[..end].to_owned();
        message.push_str(NOTICE);
        self.context
            .txn()
            .with(|txn| txn.record_effect(Effect::DebugLog(diagnostic)));
        message
    }

    /// `r3 = r1 op r2`; `ints` answers for two register or pool ints, `None`
    /// when they alone cannot (a zero divisor).
    #[inline(always)]
    fn binary_operation<I, F>(
        &mut self,
        r1: RegisterVariant,
        r2: RegisterVariant,
        r3: RegisterVariant,
        ints: I,
        operation: F,
    ) -> Result<()>
    where
        I: Fn(LpcIntInner, LpcIntInner) -> Option<LpcIntInner>,
        F: Fn(&LpcRef, &LpcRef, &TxnHandle) -> Result<LpcRef>,
    {
        let txn = &self.context.txn;
        let frame = self.stack.current_frame_mut()?;
        let shortcut = match (frame.peek_int(r1), frame.peek_int(r2)) {
            (Some(x), Some(y)) => ints(x, y),
            _ => None,
        };
        if let Some(value) = shortcut {
            return frame.set_int(txn, r3, value);
        }

        self.binary_operation_slow(r1, r2, r3, operation)
    }

    /// `r3 = r1 op r2` for any operands, `operation` doing the work.
    #[inline(never)]
    fn binary_operation_slow<F>(
        &mut self,
        r1: RegisterVariant,
        r2: RegisterVariant,
        r3: RegisterVariant,
        operation: F,
    ) -> Result<()>
    where
        F: Fn(&LpcRef, &LpcRef, &TxnHandle) -> Result<LpcRef>,
    {
        let txn = &self.context.txn;
        let frame = self.stack.current_frame_mut()?;
        let result = {
            let ref1 = &*frame.get_location(txn, r1)?;
            let ref2 = &*frame.get_location(txn, r2)?;
            operation(ref1, ref2, txn)
        };
        match result {
            Ok(value) => frame.set_location(txn, r3, value),
            Err(e) => Err(e.or_span(frame.current_debug_span())),
        }
    }

    fn unary_operation<F>(
        &mut self,
        r1: RegisterVariant,
        r2: RegisterVariant,
        operation: F,
    ) -> Result<()>
    where
        F: Fn(&LpcRef, &TxnHandle) -> Result<LpcRef>,
    {
        let txn = &self.context.txn;
        let frame = self.stack.current_frame_mut()?;
        let result = {
            let ref1 = &*frame.get_location(txn, r1)?;
            operation(ref1, txn)
        };

        match result {
            Ok(result) => frame.set_location(txn, r2, result),
            Err(e) => Err(e.or_span(frame.current_debug_span())),
        }
    }

    /// The current frame's argument list `list`; a list the function lacks
    /// is a codegen bug.
    pub(crate) fn args_of(&self, list: ArgList) -> Result<&[Arg]> {
        let function = &self.stack.current_frame()?.function;
        function
            .arg_lists
            .get(usize::from(list.0))
            .map(Vec::as_slice)
            .ok_or_else(|| {
                self.runtime_bug(format!(
                    "call names argument list {list} its function lacks"
                ))
            })
    }

    /// Whether `r1 kind r2` holds for the values in the two registers.
    #[inline(always)]
    fn holds(&self, kind: Comparison, r1: RegisterVariant, r2: RegisterVariant) -> Result<bool> {
        let frame = self.stack.current_frame()?;
        if let (Some(x), Some(y)) = (frame.peek_int(r1), frame.peek_int(r2)) {
            return Ok(kind.holds(x, y));
        }

        self.holds_slow(kind, r1, r2)
    }

    /// [`Self::holds`] for any operands.
    #[inline(never)]
    fn holds_slow(
        &self,
        kind: Comparison,
        r1: RegisterVariant,
        r2: RegisterVariant,
    ) -> Result<bool> {
        let txn = &self.context.txn;
        let frame = self.stack.current_frame()?;
        let ref1 = &*frame.get_location(txn, r1)?;
        let ref2 = &*frame.get_location(txn, r2)?;
        if matches!(
            (ref1, ref2),
            (LpcRef::Bytes(_), LpcRef::String(_)) | (LpcRef::String(_), LpcRef::Bytes(_))
        ) {
            return Err(self.runtime_error(BYTES_STRING_MIX));
        }
        Ok(ref1.compare(kind, ref2, txn))
    }

    /// Write 1 or 0 to `r3` for whether `r1 kind r2` holds.
    fn compare_into(
        &mut self,
        kind: Comparison,
        r1: RegisterVariant,
        r2: RegisterVariant,
        r3: RegisterVariant,
    ) -> Result<()> {
        let out = self.holds(kind, r1, r2)? as LpcIntInner;

        set_location(
            &mut self.stack,
            &self.context.txn,
            r3,
            LpcRef::Int(LpcInt(out)),
        )
    }

    /// convenience helper to generate runtime errors
    #[inline]
    fn runtime_error<T: AsRef<str>>(&self, msg: T) -> LpcError {
        self.stack.runtime_error(msg)
    }

    /// convenience helper to generate runtime bugs
    #[inline]
    fn runtime_bug<T: AsRef<str>>(&self, msg: T) -> LpcError {
        self.stack.runtime_bug(msg)
    }

    #[inline]
    fn array_index_error(&self, index: &LpcRef, length: usize) -> LpcError {
        let type_error = match index {
            LpcRef::Int(_) => String::new(),
            other => format!("; expected int, got {}", other.type_name()),
        };
        self.runtime_error(format!(
            "Attempting to access index {index} in an array of length {length}{type_error}"
        ))
    }
    /// Pop the top frame: its `r0` becomes the caller's, or the task's
    /// result when it was the last. The frame drops in its slot; moved out
    /// first, it reloaded wide.
    #[inline]
    fn pop_frame(&mut self) -> Result<()> {
        let Some(frame) = self.stack.last_mut() else {
            return Ok(());
        };
        trace!("Returning from function: {}", frame.function.name());
        #[cfg(test)]
        if frame.function.name() != lpc_rs_core::INIT_PROGRAM {
            self.popped_frame = Some(frame.clone());
        }
        let result = std::mem::take(&mut frame.registers[0]);
        let depth = self.stack.len() - 1;
        self.stack.truncate(depth);
        match self.stack.current_frame_mut() {
            Ok(caller) => caller.registers[0] = result,
            Err(_) => self.context.set_result(result)?,
        }
        Ok(())
    }

    // /// Negotiate how much space needs to be made for a call to a function pointer.
    // ///
    // /// # Arguments
    // ///
    // /// num_args: the number of arguments actually passed to the function for this call
    // /// partial_args: the arguments that were passed to the function when the function pointer was created
    // ///
    // /// # Returns
    // ///
    // /// The maximum number of arguments that space needs to be made for.
    // #[instrument(skip_all)]
    // #[inline]
    // fn calculate_max_arg_length<T>(num_args: usize, partial_args: &[Option<T>]) -> usize {
    //     let none_args = partial_args.iter().filter(|a| a.is_none()).count();
    //     partial_args.len() + num_args.saturating_sub(none_args)
    // }

    #[inline]
    pub fn result(&self) -> Option<LpcRef> {
        self.context.result()
    }

    /// Run against an explicit committer, so a test can inject a rejection,
    /// and return the stats.
    #[cfg(test)]
    pub(crate) async fn eval_with_committer(
        &mut self,
        tx: &flume::Sender<CommitProtocol>,
        seed: &TaskSeed,
    ) -> (Result<()>, RetryStats) {
        self.seed = Some(seed.clone());
        self.timeout_ms = None;
        crate::interpreter::stm::run_attempts(
            tx,
            &crate::interpreter::stm::AttemptTelemetry::default(),
            None,
            self,
        )
        .await
    }
}

/// Saves stacks only on cancellation, without sampling the instruction loop.
struct RunningTask<'a, const N: usize> {
    task: &'a mut Task<N>,
    finished: bool,
}

impl<const N: usize> Drop for RunningTask<'_, N> {
    fn drop(&mut self) {
        if !self.finished && !self.task.stack.is_empty() {
            let span = self
                .task
                .stack
                .last()
                .and_then(CallFrame::current_debug_span);
            self.task.context.txn().record_interruption(
                span,
                self.task.stack.stack_trace(),
                crate::interpreter::error_frames::capture(
                    &self.task.stack,
                    self.task.context.txn(),
                ),
            );
        }
    }
}

#[async_trait::async_trait]
impl<const STACKSIZE: usize> AttemptBody for Task<STACKSIZE> {
    fn is_nested(&self) -> bool {
        self.joins_parent
    }

    fn origin(&self) -> Option<crate::interpreter::stm::CommitOrigin> {
        self.seed.as_ref().map(|seed| {
            crate::interpreter::stm::CommitOrigin::new(&seed.process, seed.entry.name())
        })
    }

    fn describe_cell(&self, cell: crate::interpreter::stm::VarId) -> Option<String> {
        self.context
            .txn
            .with(|txn| txn.describe_cell(self.context.object_space(), cell))
    }

    fn take_compilation_time(&mut self) -> std::time::Duration {
        self.context.txn.with(|txn| txn.take_compilation_time())
    }

    fn timeout_ms(&self) -> u64 {
        self.timeout_ms.unwrap_or(0)
    }

    fn timeout_error(&self) -> LpcError {
        self.context
            .txn()
            .with_interruption(LpcError::runtime(format!(
                "evaluation limit of {}ms has been reached",
                self.timeout_ms()
            )))
    }

    async fn begin_attempt(
        &mut self,
        tx: &flume::Sender<CommitProtocol>,
    ) -> Result<Option<LiveSnapshot>> {
        self.open_attempt(tx).await
    }

    async fn commit_phase(
        &mut self,
        tx: &flume::Sender<CommitProtocol>,
        _live: LiveSnapshot,
    ) -> Result<(
        std::result::Result<(), crate::interpreter::stm::Conflict>,
        Vec<Effect>,
    )> {
        // Clone the changeset, not take it: the result's payload is read
        // through this handle after the commit, against the pre-commit
        // snapshot plus this changeset.
        let changeset = self.context.txn.with(|t| t.clone_changeset());
        let commit = commit_changeset(tx, changeset).await?;
        let effects = self.context.txn.with(|t| t.take_effects());
        Ok((commit, effects))
    }

    async fn deliver(&mut self, effects: Vec<Effect>) -> Result<()> {
        if !effects.is_empty() {
            flush_effects(&self.context.global_state, effects).await;
        }
        Ok(())
    }
}

#[cfg(test)]
mod stm_retry_tests {
    use std::time::Duration;

    use indoc::indoc;
    use lpc_rs_utils::{config::ConfigBuilder, debug_log::DebugLog};

    use super::*;
    use crate::{
        compile_time_config::MAX_CALL_STACK_SIZE,
        interpreter::{
            lpc_int::LpcInt,
            stm::{CommitProtocol, Committer},
        },
        test_support::{run_prog, run_prog_with_config},
    };

    /// Run the program's `foo()` through the retry loop against `tx`.
    async fn eval_foo(
        task: &mut Task<MAX_CALL_STACK_SIZE>,
        tx: &flume::Sender<CommitProtocol>,
    ) -> (Result<()>, RetryStats) {
        let process = task.context.process().clone();
        let f = process
            .initial_program()
            .unmangled_functions
            .get("foo")
            .cloned()
            .expect("program should define foo()");
        let seed = TaskSeed {
            process,
            entry: SeedEntry::Function(f),
            args: Vec::new(),
            initializes: false,
        };
        task.eval_with_committer(tx, &seed).await
    }

    /// The committer thread `run_attempts` needs; join it through the returned handle.
    fn committer() -> (flume::Sender<CommitProtocol>, std::thread::JoinHandle<()>) {
        let (tx, rx) = flume::bounded(4);
        let committer_tx = tx.clone();
        let handle = std::thread::spawn(move || {
            Committer::new().run(committer_tx, rx);
        });
        (tx, handle)
    }

    async fn eval_efun_seed(
        task: &mut Task<MAX_CALL_STACK_SIZE>,
        name: &str,
        args: Vec<LpcRef>,
    ) -> Result<()> {
        let (tx, handle) = committer();
        let seed = TaskSeed {
            process: task.context.process().clone(),
            entry: SeedEntry::Function(
                crate::interpreter::efun::EFUN_FUNCTIONS[name]
                    .clone()
                    .into(),
            ),
            args: args.into_iter().map(SeedArg::Value).collect(),
            initializes: false,
        };
        let (res, _) = task.eval_with_committer(&tx, &seed).await;
        tx.send(CommitProtocol::Close).expect("committer open");
        drop(tx);
        let _ = handle.join();
        res
    }

    #[tokio::test]
    async fn an_efun_seed_answers_through_an_entry_frame() {
        let mut task = run_prog("int x;").await;

        eval_efun_seed(&mut task, "intp", vec![LpcRef::from(1)])
            .await
            .unwrap();

        assert_eq!(task.result(), Some(LpcRef::from(1)));
        assert!(task.stack.is_empty());
        assert!(task.popped_frame.as_ref().unwrap().is_entry());
    }

    #[tokio::test]
    async fn an_efun_seed_runs_as_the_owner() {
        let mut task = run_prog("int x;").await;
        let owner = task.context.process().clone();

        eval_efun_seed(&mut task, "this_object", vec![])
            .await
            .unwrap();

        let LpcRef::Object(got) = task.result().unwrap() else {
            panic!("an object");
        };
        assert!(Arc::ptr_eq(&got.upgrade().unwrap(), &owner));
    }

    #[tokio::test]
    async fn an_efun_seed_has_no_previous_object() {
        let mut task = run_prog("int x;").await;

        eval_efun_seed(&mut task, "previous_object", vec![])
            .await
            .unwrap();

        assert_eq!(task.result(), Some(LpcRef::from(0)));
    }

    #[tokio::test]
    async fn a_callback_efun_seed_walks_its_callbacks_through_the_entry_frame() {
        // Committed globals, not a value minted here: `eval_efun_seed`'s
        // committer starts from an empty world.
        let code = indoc! { r#"
            int one(int x) { return x; }
            function f;
            mixed *arr;
            void create() { f = &one(); arr = ({ 1, 2 }); }
        "# };
        let mut task = run_prog(code).await;
        let pointer = crate::test_support::committed_global(&task, "f");
        let array = crate::test_support::committed_global(&task, "arr");
        let tx = task.context.global_state.committer_tx.clone();
        let seed = TaskSeed {
            process: task.context.process().clone(),
            entry: SeedEntry::Function(
                crate::interpreter::efun::EFUN_FUNCTIONS["map"]
                    .clone()
                    .into(),
            ),
            args: vec![SeedArg::Value(array), SeedArg::Value(pointer)],
            initializes: false,
        };

        let (res, _) = task.eval_with_committer(&tx, &seed).await;
        res.unwrap();

        let got = task
            .result()
            .unwrap()
            .with_array(task.context.txn(), |arr| arr.to_vec())
            .unwrap();
        assert_eq!(got, vec![LpcRef::from(1), LpcRef::from(2)]);
        assert!(task.stack.is_empty());
    }

    const CODE: &str = indoc! { r##"
            int foo() { return 10; }
        "##};

    macro_rules! assert_result_is_ten {
        ($task:expr) => {
            let LpcRef::Int(LpcInt(v)) = $task.result().expect("result should be set") else {
                panic!("result is not an int");
            };
            assert_eq!(v, 10, "foo() must return 10");
        };
    }

    #[tokio::test]
    async fn clean_run_commits_in_one_attempt() {
        let mut task = run_prog(CODE).await;
        let (tx, rx) = flume::bounded(4);
        let committer_tx = tx.clone(); // keep `tx` for the final `Close`
        let handle = std::thread::spawn(move || Committer::new().run(committer_tx, rx));

        let (res, stats) = eval_foo(&mut task, &tx).await;
        assert!(res.is_ok());
        assert_eq!(stats.attempts, 1);
        assert_eq!(stats.conflicts, 0);
        assert_result_is_ten!(task);

        tx.send(CommitProtocol::Close)
            .expect("committer channel closed");
        drop(tx);
        let _ = handle.join();
    }

    #[tokio::test]
    async fn task_reruns_to_same_result_after_synthetic_abort() {
        let mut task = run_prog(CODE).await;
        // A committer that rejects the FIRST commit: the task's only commit
        // in a clean run. With the transaction empty, the rejection can only
        // come from this hook, so the test isolates the re-run path.
        let (tx, rx) = flume::bounded(4);
        let committer_tx = tx.clone(); // keep `tx` for the final `Close`
        let handle = std::thread::spawn(move || {
            let committer = Committer::new();
            committer.run_with_rejections(committer_tx, rx, 1)
        });

        let (res, stats) = eval_foo(&mut task, &tx).await;
        assert!(res.is_ok());
        assert_eq!(stats.attempts, 2, "first commit rejected, re-run commits");
        assert_eq!(stats.conflicts, 1);
        // The load-bearing assertion: the re-run from the seed produced the
        // same result as a clean run (see clean_run_commits_in_one_attempt).
        assert_result_is_ten!(task);

        tx.send(CommitProtocol::Close)
            .expect("committer channel closed");
        drop(tx);
        let _ = handle.join();
    }

    #[tokio::test]
    async fn callback_origin_survives_a_rejected_attempt() {
        for origin in [CallOrigin::Driver, CallOrigin::CallOut] {
            let mut task = run_prog("string probe() { return origin(); }").await;
            let process = task.context.process().clone();
            let function = process
                .initial_program()
                .lookup_function("probe")
                .unwrap()
                .clone();
            let seed = TaskSeed {
                entry: SeedEntry::Callback {
                    function,
                    owner: Arc::downgrade(&process),
                    simul: None,
                    local: None,
                    name: Some("probe".into()),
                    origin,
                    call_out_player: None,
                },
                process,
                args: Vec::new(),
                initializes: false,
            };
            let (tx, rx) = flume::bounded(4);
            let committer_tx = tx.clone();
            let handle = std::thread::spawn(move || {
                Committer::new().run_with_rejections(committer_tx, rx, 1)
            });
            let (result, stats) = task.eval_with_committer(&tx, &seed).await;
            tx.send(CommitProtocol::Close).unwrap();
            drop(tx);
            handle.join().unwrap();

            result.unwrap();
            assert_eq!(stats.attempts, 2);
            assert_eq!(stats.conflicts, 1);
            assert_eq!(task.result(), Some(LpcRef::from(origin.as_str())));
        }
    }

    const SCAN_CODE: &str = indoc! { r##"
        int hits;
        int foo() { int n; sscanf("hits 10", "hits %d", n); hits += n; return hits; }
    "##};

    #[tokio::test]
    async fn call_out_retry_restores_player_and_discards_the_rejected_schedule() {
        let config = crate::test_config_builder!()
            .call_out_preserve_player(true)
            .build()
            .unwrap();
        let mut task = run_prog_with_config(
            r#"
            void tick() {}
            int probe() {
                int correct_player = this_player() == this_object();
                call_out(tick, 100);
                set_this_player(nil);
                return correct_player;
            }
        "#,
            Arc::new(config),
        )
        .await;
        let process = task.context.process.clone();
        let seed = TaskSeed {
            entry: SeedEntry::Callback {
                function: process
                    .initial_program()
                    .lookup_function("probe")
                    .unwrap()
                    .clone(),
                owner: Arc::downgrade(&process),
                simul: None,
                local: None,
                name: Some("probe".into()),
                origin: CallOrigin::CallOut,
                call_out_player: Some(Arc::downgrade(&process)),
            },
            process: process.clone(),
            args: Vec::new(),
            initializes: false,
        };
        let (tx, rx) = flume::bounded(4);
        let committer_tx = tx.clone();
        let handle =
            std::thread::spawn(move || Committer::new().run_with_rejections(committer_tx, rx, 1));
        let (result, stats) = task.eval_with_committer(&tx, &seed).await;
        tx.send(CommitProtocol::Close).unwrap();
        drop(tx);
        handle.join().unwrap();

        result.unwrap();
        assert_eq!(stats.attempts, 2);
        assert_eq!(stats.conflicts, 1);
        assert_eq!(task.result(), Some(LpcRef::from(1)));
        task.context.global_state.with_call_outs(|calls| {
            assert_eq!(calls.len(), 1);
            let call = calls.queue().iter().next().unwrap().1;
            assert!(
                call.player
                    .as_ref()
                    .unwrap()
                    .ptr_eq(&Arc::downgrade(&process))
            );
        });
    }

    #[tokio::test]
    async fn a_retried_task_recreates_its_clone_with_constructor_arguments() {
        let mut task = run_prog(
            r#"
            int value;
            void create(int start) { value = start; }
            int query_value() { return value; }
            int foo() {
                mixed *args = ({ 42 });
                object copy = clone_object(file_name(this_object()), args...);
                return copy->query_value();
            }
        "#,
        )
        .await;
        let prototype = task.context.process().clone();
        let path = prototype.filename().to_string();
        let (tx, rx) = flume::bounded(4);
        let committer_tx = tx.clone();
        let handle =
            std::thread::spawn(move || Committer::new().run_with_rejections(committer_tx, rx, 1));

        let (result, stats) = eval_foo(&mut task, &tx).await;
        tx.send(CommitProtocol::Close).unwrap();
        drop(tx);
        handle.join().unwrap();

        result.unwrap();
        assert_eq!(stats.attempts, 2);
        assert_eq!(stats.conflicts, 1);
        assert_eq!(task.result(), Some(LpcRef::from(42)));
        let objects = task.context.object_space();
        assert!(objects.lookup(format!("{path}#0")).is_none());
        assert!(objects.lookup(format!("{path}#1")).is_some());
    }

    /// `n` is the `ref` `sscanf` writes each attempt; a leaked first-attempt
    /// `hits += n` would read 20 instead of 10.
    #[tokio::test]
    async fn a_retried_task_writes_its_ref_arguments_once() {
        let mut task = run_prog(SCAN_CODE).await;
        let (tx, rx) = flume::bounded(4);
        let committer_tx = tx.clone();
        let handle =
            std::thread::spawn(move || Committer::new().run_with_rejections(committer_tx, rx, 1));
        let (res, stats) = eval_foo(&mut task, &tx).await;
        assert!(res.is_ok());
        assert_eq!(stats.attempts, 2, "first commit rejected, re-run commits");
        assert_eq!(stats.conflicts, 1);
        assert_result_is_ten!(task);
        tx.send(CommitProtocol::Close)
            .expect("committer channel closed");
        drop(tx);
        let _ = handle.join();
    }

    const RESOLVE_CODE: &str = indoc! { r##"
        int hits;
        string *parse_command_id_list() { return ({ "thing" }); }
        int foo() { mixed *items; parse_command("thing", ({ this_object() }), "%i", items); hits += items[0]; return hits; }
    "##};

    /// The resolver is rebuilt by the retry: a leaked first-attempt result
    /// would read 2 instead of 1.
    #[tokio::test]
    async fn a_retried_task_resolves_from_scratch() {
        let mut task = run_prog(RESOLVE_CODE).await;
        let (tx, rx) = flume::bounded(4);
        let committer_tx = tx.clone();
        let handle =
            std::thread::spawn(move || Committer::new().run_with_rejections(committer_tx, rx, 1));
        let (res, stats) = eval_foo(&mut task, &tx).await;
        assert!(res.is_ok());
        assert_eq!(stats.attempts, 2, "first commit rejected, re-run commits");
        assert_eq!(stats.conflicts, 1);
        let LpcRef::Int(LpcInt(v)) = task.result().expect("result should be set") else {
            panic!("result is not an int");
        };
        assert_eq!(v, 1, "foo() must return 1");
        tx.send(CommitProtocol::Close)
            .expect("committer channel closed");
        drop(tx);
        let _ = handle.join();
    }

    /// Forwards bytes written to it (via `AsyncWriteExt::write_all`) to a
    /// channel, so a test can read exactly what a [`DebugLog`] emitted.
    struct CapturingWriter(tokio::sync::mpsc::Sender<Vec<u8>>);

    impl tokio::io::AsyncWrite for CapturingWriter {
        fn poll_write(
            self: std::pin::Pin<&mut Self>,
            _cx: &mut std::task::Context<'_>,
            buf: &[u8],
        ) -> std::task::Poll<std::io::Result<usize>> {
            let _ = self.get_mut().0.try_send(buf.to_vec());
            std::task::Poll::Ready(Ok(buf.len()))
        }

        fn poll_flush(
            self: std::pin::Pin<&mut Self>,
            _cx: &mut std::task::Context<'_>,
        ) -> std::task::Poll<std::io::Result<()>> {
            std::task::Poll::Ready(Ok(()))
        }

        fn poll_shutdown(
            self: std::pin::Pin<&mut Self>,
            _cx: &mut std::task::Context<'_>,
        ) -> std::task::Poll<std::io::Result<()>> {
            std::task::Poll::Ready(Ok(()))
        }
    }

    /// A retried task's physical output must fire exactly once: the
    /// first attempt is rejected (and its recorded output discarded), the
    /// re-run records it again, and only the committed attempt's output is
    /// delivered.
    #[tokio::test]
    async fn retried_task_output_emits_exactly_once() {
        use lpc_rs_utils::config::ConfigBuilder;

        const CODE: &str = indoc! { r##"
                int foo() {
                    write("one\n");
                    return 10;
                }
            "##};

        let (out_tx, mut out_rx) = tokio::sync::mpsc::channel::<Vec<u8>>(16);
        let log = DebugLog::new(CapturingWriter(out_tx));
        let config = ConfigBuilder::default()
            .lib_dir("./tests/fixtures/code")
            .simul_efun_file("/secure/simul_efuns")
            .debug_log(log)
            .build()
            .unwrap();

        let mut task = run_prog_with_config(CODE, std::sync::Arc::new(config)).await;

        // A committer that rejects the FIRST commit, so `foo()` runs twice:
        // attempt 1 records its output then is discarded, attempt 2 commits.
        let (tx, rx) = flume::bounded(4);
        let committer_tx = tx.clone();
        let handle = std::thread::spawn(move || {
            let committer = Committer::new();
            committer.run_with_rejections(committer_tx, rx, 1)
        });

        let (res, stats) = eval_foo(&mut task, &tx).await;
        assert!(res.is_ok(), "task failed: {:?}", res);
        assert_eq!(stats.attempts, 2, "first commit rejected, re-run commits");
        assert_eq!(stats.conflicts, 1);

        // The load-bearing assertion: the debug log received the write
        // exactly once, despite the task running to completion twice. The
        // drain is bounded: the flush happened before `eval_foo` returned,
        // so the messages are already buffered; the receiver's EOF would
        // only come when the task's `GlobalState` drops, which we don't do.
        let mut seen = Vec::new();
        while let Ok(Some(chunk)) =
            tokio::time::timeout(Duration::from_millis(100), out_rx.recv()).await
        {
            seen.extend(chunk);
        }
        let got = String::from_utf8(seen).expect("utf-8 output");
        assert_eq!(
            got, "one\n",
            "aborted attempt's output must not be delivered; the committed \
            attempt's output must be delivered exactly once"
        );

        tx.send(CommitProtocol::Close)
            .expect("committer channel closed");
        drop(tx);
        let _ = handle.join();
    }

    /// A retried task's file write lands once: the first attempt's recorded
    /// append is discarded with it, the re-run's is the one delivered.
    #[tokio::test]
    async fn a_retried_write_file_lands_once() {
        use lpc_rs_utils::config::ConfigBuilder;

        use crate::test_support::TempLib;

        let root = TempLib::new("retried-write");
        std::fs::create_dir_all(root.join("secure")).unwrap();
        std::fs::write(root.join("secure/simul_efuns.c"), "").unwrap();
        let config = ConfigBuilder::default()
            .lib_dir(root.to_str().unwrap())
            .simul_efun_file("/secure/simul_efuns")
            .build()
            .unwrap();
        let mut task = run_prog_with_config(
            r#"int foo() { write_file("/out.txt", "one\n"); return 10; }"#,
            std::sync::Arc::new(config),
        )
        .await;
        task.context
            .global_state
            .object_space
            .create_process_from_code(
                "/secure/master.c",
                "int valid_write(string p, string e, object c, string g) { return 1; }",
            )
            .await
            .unwrap();

        let (tx, rx) = flume::bounded(4);
        let committer_tx = tx.clone();
        let handle =
            std::thread::spawn(move || Committer::new().run_with_rejections(committer_tx, rx, 1));
        let (res, stats) = eval_foo(&mut task, &tx).await;
        assert!(res.is_ok(), "{res:?}");
        assert_eq!(stats.attempts, 2, "first commit rejected, re-run commits");
        assert_eq!(
            std::fs::read_to_string(root.join("out.txt")).unwrap(),
            "one\n",
            "the aborted attempt's append never landed; the committed one landed once"
        );
        tx.send(CommitProtocol::Close)
            .expect("committer channel closed");
        drop(tx);
        let _ = handle.join();
    }

    #[tokio::test]
    async fn finite_calls_publish_the_configured_deadline_to_the_attempt_runner() {
        let vm = crate::interpreter::vm::Vm::new(crate::test_support::test_config());
        let mut task = vm
            .initialize_process_from_code(
                "/deadline-configuration.c",
                "int complete() { return 1; }",
            )
            .await
            .unwrap();
        let function = task
            .context
            .process()
            .initial_program()
            .lookup_function("complete")
            .unwrap()
            .clone();

        for timeout_ms in [25_000, 0, 1_000] {
            task.timed_eval(function.clone(), &[], timeout_ms)
                .await
                .unwrap();

            assert_eq!(
                crate::interpreter::stm::AttemptBody::timeout_ms(&task),
                timeout_ms
            );
            assert_eq!(task.result(), Some(LpcRef::from(1)));
        }
    }

    #[tokio::test]
    async fn binary_shortcuts_run_for_integers_and_fall_back_when_declined() {
        use std::cell::Cell;

        use crate::interpreter::bank::RefBank;

        let vm = crate::interpreter::vm::Vm::new(crate::test_support::test_config());
        let (mut task, _live) =
            crate::test_support::task_at(&vm, "void create() {}", |_| true).await;
        let [left, right, destination] = [0, 1, 2].map(|i| Register(i).as_local());
        task.stack.current_frame_mut().unwrap().registers =
            RefBank::new(vec![6.into(), 3.into(), 0.into()]);
        let shortcuts = Cell::new(0);
        let fallbacks = Cell::new(0);

        task.binary_operation(
            left,
            right,
            destination,
            |x, y| {
                shortcuts.set(shortcuts.get() + 1);
                Some(x + y)
            },
            |x, y, txn| {
                fallbacks.set(fallbacks.get() + 1);
                x.add(y, txn)
            },
        )
        .unwrap();
        assert_eq!((shortcuts.get(), fallbacks.get()), (1, 0));
        assert_eq!(
            task.stack.current_frame().unwrap().registers[2u16],
            LpcRef::from(9)
        );

        task.stack.current_frame_mut().unwrap().registers[1u16] = LpcRef::from(0);
        let error = task
            .binary_operation(
                left,
                right,
                destination,
                |x, y| {
                    shortcuts.set(shortcuts.get() + 1);
                    crate::interpreter::lpc_ref::int_div(x, y)
                },
                |x, y, _| {
                    fallbacks.set(fallbacks.get() + 1);
                    x.div(y)
                },
            )
            .unwrap_err();
        assert!(error.to_string().contains("Division by zero"), "{error}");
        assert_eq!((shortcuts.get(), fallbacks.get()), (2, 1));

        task.stack.current_frame_mut().unwrap().registers[1u16] = LpcRef::from(3.0);
        task.binary_operation(
            left,
            right,
            destination,
            |_, _| panic!("a float must use the general operation"),
            |x, y, txn| {
                fallbacks.set(fallbacks.get() + 1);
                x.add(y, txn)
            },
        )
        .unwrap();
        assert_eq!((shortcuts.get(), fallbacks.get()), (2, 2));
        assert_eq!(
            task.stack.current_frame().unwrap().registers[2u16],
            LpcRef::from(9.0)
        );
    }
    #[tokio::test]
    async fn diagnostic_truncation_stays_within_the_budget_at_a_multibyte_boundary() {
        use std::time::Duration;

        let vm = crate::interpreter::vm::Vm::new(crate::test_support::test_config());
        let (task, _live) = crate::test_support::task_at(&vm, "void create() {}", |_| true).await;
        let limit = MAX_STRING_LENGTH / 2;
        let notice = "\n[diagnostic truncated; full diagnostic in debug log]\n";
        let cut = limit - notice.len();
        let error = (0..4)
            .map(|padding| {
                LpcError::runtime(format!("{}{}", "x".repeat(padding), "🙂".repeat(limit)))
                    .with_catch_diagnostics()
            })
            .find(|error| !error.catch_diagnostic().unwrap().is_char_boundary(cut))
            .expect("the diagnostic budget cuts through a four-byte scalar");
        let (tx, rx) = flume::bounded(1);

        // Keep this off Tokio's blocking pool so a stuck formatter cannot block runtime shutdown.
        let worker = std::thread::spawn(move || {
            tx.send(task.catch_message(&error)).unwrap();
        });
        let message = rx
            .recv_timeout(Duration::from_secs(2))
            .expect("formatting a bounded diagnostic must make progress");
        worker.join().unwrap();

        assert!(
            message.len() <= limit,
            "{} bytes exceeds {limit}",
            message.len()
        );
        assert!(message.ends_with(notice));
        assert!(message.contains('🙂'));
    }
    #[tokio::test]
    async fn attempt_callbacks_describe_cells_and_drain_compilation_time() {
        use std::time::Duration;

        use crate::interpreter::stm::{AttemptBody, VarId};

        let vm = crate::interpreter::vm::Vm::new(crate::test_support::test_config());
        let (mut task, _live) =
            crate::test_support::task_at(&vm, "int marker; void create() {}", |_| true).await;
        let cell = task.context.process().initial_image().var_id(0);
        let description =
            AttemptBody::describe_cell(&task, cell).expect("the process owns this global");
        assert!(description.contains("marker"), "{description}");
        assert!(description.contains("/main"), "{description}");
        assert_eq!(AttemptBody::describe_cell(&task, VarId::new()), None);

        let timer = task.context.txn.time_compilation();
        tokio::time::sleep(Duration::from_millis(1)).await;
        drop(timer);
        assert!(AttemptBody::take_compilation_time(&mut task) > Duration::ZERO);
        assert_eq!(
            AttemptBody::take_compilation_time(&mut task),
            Duration::ZERO
        );
    }
    #[tokio::test(start_paused = true)]
    async fn queued_cleanup_rechecks_a_disabled_scheduler_and_a_replaced_process() {
        use crate::interpreter::CommittedReader;
        use std::time::Duration;

        let code = "int calls; int clean_up() { calls++; return 1; }";
        for (interval, replaced) in [(0u64, false), (10u64, true)] {
            let config = crate::test_config_builder!()
                .clean_up_interval(interval)
                .max_execution_time(0u64)
                .build()
                .unwrap();
            let vm = crate::interpreter::vm::Vm::new(config);
            let process = vm
                .initialize_process_from_code("/cleanup-admission.c", code)
                .await
                .unwrap()
                .context
                .process;
            if replaced {
                let replacement = vm
                    .global_state
                    .object_space
                    .create_process_from_code("/cleanup-admission.c", code)
                    .await
                    .unwrap();
                assert!(!Arc::ptr_eq(&process, &replacement));
            }
            tokio::time::advance(Duration::from_secs(10)).await;
            assert!(
                process
                    .cleanup
                    .as_ref()
                    .unwrap()
                    .is_idle(Duration::from_secs(interval))
            );
            let context = crate::interpreter::task::task_template::TaskTemplate::from(
                vm.global_state.clone(),
            )
            .into_task_context(process.clone());
            let mut task =
                Task::<{ crate::compile_time_config::MAX_CALL_STACK_SIZE }>::new(context);

            task.timed_eval_seed(
                TaskSeed {
                    process: process.clone(),
                    entry: SeedEntry::CleanUp,
                    args: vec![],
                    initializes: false,
                },
                0,
            )
            .await
            .unwrap();

            assert_eq!(
                vm.global_state.committed_global(&process, 0u16),
                LpcRef::from(0)
            );
        }
    }
    #[tokio::test]
    async fn zero_mode_initializer_frames_keep_unwritten_globals_lazy() {
        let (program, _, _) =
            crate::test_support::compile_prog("int marker; string text; void create() {}").await;
        let process = Arc::new(Process::new(program));
        let function = process
            .initial_program()
            .functions
            .values()
            .find(|function| function.name() == lpc_rs_core::INIT_GLOBALS)
            .unwrap()
            .clone();
        let txn = TxnHandle::empty();
        assert_eq!(txn.null_mode(), NullMode::Zero);
        let seed = TaskSeed {
            process: process.clone(),
            entry: SeedEntry::Function(function.clone()),
            args: vec![],
            initializes: true,
        };

        let _frame = seed
            .build_call_frame(process.clone(), function, &txn, None)
            .unwrap();

        for index in 0..2u16 {
            let cell = process.initial_image().var_id(index);
            assert_eq!(txn.with(|txn| txn.read(cell)), None);
        }
    }
    #[tokio::test]
    async fn an_initialized_system_seed_does_not_republish_a_replaced_object() {
        use crate::interpreter::CommittedReader;

        let vm = crate::interpreter::vm::Vm::new(crate::test_support::test_config());
        let code = "int creates; void create() { creates++; }";
        let original = vm
            .initialize_process_from_code("/secure/master.c", code)
            .await
            .unwrap()
            .context
            .process;
        let space = &vm.global_state.object_space;
        assert!(space.is_system_key(&space.process_key(&original)));
        let replacement = space
            .create_process_from_code("/secure/master.c", code)
            .await
            .unwrap();
        assert!(!Arc::ptr_eq(&original, &replacement));
        let context =
            crate::interpreter::task::task_template::TaskTemplate::from(vm.global_state.clone())
                .into_task_context(original.clone());

        Task::<{ crate::compile_time_config::MAX_CALL_STACK_SIZE }>::bootstrap_system_process(
            context,
        )
        .await
        .unwrap();

        assert!(Arc::ptr_eq(
            &space.lookup("/secure/master").unwrap(),
            &replacement
        ));
        assert_eq!(
            vm.global_state.committed_global(&original, 0u16),
            LpcRef::from(1)
        );
    }
    #[tokio::test]
    async fn a_missing_named_entry_reports_its_completion() {
        use crate::test_support::log_capture::LogCapture;
        use tracing::instrument::WithSubscriber;

        let vm = crate::interpreter::vm::Vm::new(crate::test_support::test_config());
        let process = vm
            .initialize_process_from_code("/missing-apply.c", "void create() {}")
            .await
            .unwrap()
            .context
            .process;
        let context =
            crate::interpreter::task::task_template::TaskTemplate::from(vm.global_state.clone())
                .into_task_context(process.clone());
        let mut task = Task::<{ crate::compile_time_config::MAX_CALL_STACK_SIZE }>::new(context);
        let log = LogCapture::default();

        task.timed_eval_seed(
            TaskSeed {
                process,
                entry: SeedEntry::Named("missing_named_apply".into()),
                args: vec![],
                initializes: false,
            },
            0,
        )
        .with_subscriber(log.subscriber("lpc_rs::applies=debug"))
        .await
        .unwrap();

        assert!(task.result().is_none());
        let output = log.contents();
        assert!(output.contains("Applying function"), "{output}");
        assert!(
            output.contains("Missing optional apply; using driver fallback"),
            "{output}"
        );
        assert!(output.contains("missing_named_apply"), "{output}");
    }
    #[tokio::test]
    async fn a_finished_error_does_not_leave_cancellation_metadata() {
        let vm = crate::interpreter::vm::Vm::new(crate::test_support::test_config());
        let mut task = vm
            .initialize_process_from_code(
                "/finished-error.c",
                "int fail() { int zero; return 1 / zero; }",
            )
            .await
            .unwrap();
        let function = task
            .context
            .process()
            .initial_program()
            .lookup_function("fail")
            .unwrap()
            .clone();

        let error = task.timed_eval(function, &[], 0).await.unwrap_err();
        assert!(error.to_string().contains("Division by zero"), "{error}");
        let unrelated = task
            .context
            .txn()
            .with_interruption(LpcError::runtime("unrelated failure"));

        assert!(unrelated.span().is_none(), "{unrelated:?}");
    }

    #[tokio::test(start_paused = true)]
    async fn queued_cleanup_skips_a_process_retired_in_the_parent_attempt() {
        use std::time::Duration;

        let config = crate::test_config_builder!()
            .clean_up_interval(10u64)
            .max_execution_time(0u64)
            .build()
            .unwrap();
        let vm = crate::interpreter::vm::Vm::new(config);
        let process = vm
            .initialize_process_from_code(
                "/retired-cleanup.c",
                "int calls; int clean_up() { calls++; return 1; }",
            )
            .await
            .unwrap()
            .context
            .process;
        tokio::time::advance(Duration::from_secs(10)).await;
        let live = start_txn(&vm.global_state.committer_tx).await.unwrap();
        let txn = TxnHandle::new(Transaction::new(live.inner.clone()));
        let cell = *process.cell.get_or_init(|| {
            vm.global_state
                .object_space
                .cell_id(&vm.global_state.object_space.process_key(&process))
        });
        let global = process.initial_image().var_id(0);
        let before = txn.with(|txn| txn.read(global));
        txn.with(|txn| txn.remove_object(cell, process.clone()));
        assert!(!process.is_live(&txn));
        assert!(process.is_initialized(&txn));
        assert!(Arc::ptr_eq(
            &vm.global_state
                .object_space
                .lookup("/retired-cleanup")
                .unwrap(),
            &process
        ));
        let mut context =
            crate::interpreter::task::task_template::TaskTemplate::from(vm.global_state.clone())
                .into_task_context(process.clone());
        context.txn = txn.clone();
        let mut task = Task::<{ crate::compile_time_config::MAX_CALL_STACK_SIZE }>::new(context);

        task.timed_eval_seed(
            TaskSeed {
                process,
                entry: SeedEntry::CleanUp,
                args: vec![],
                initializes: false,
            },
            0,
        )
        .await
        .unwrap();

        assert_eq!(txn.with(|txn| txn.read(global)), before);
    }
}
