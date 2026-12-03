use std::{
    fmt::Debug,
    path::PathBuf,
    sync::{Arc, atomic::Ordering},
};

use arc_swap::ArcSwapAny;
use delegate::delegate;
use lpc_rs_asm::instruction::{Arg, ArgList};
use lpc_rs_core::{INIT_PROGRAM, RegisterSize, lpc_path::LpcPath};
use lpc_rs_errors::{LpcError, Result, span::Span};
use lpc_rs_function_support::program_function::ProgramFunction;
use lpc_rs_utils::config::Config;
use smallvec::SmallVec;

use crate::command::{
    presence::forget_destruct,
    registry::{ActorRules, VerbRules},
};
use crate::interpreter::{
    call_frame::{CallFrame, FrameReceiver},
    call_origin::CallOrigin,
    call_stack::CallStack,
    continuation::{Continuation, EfunContinuation, Pending},
    efun::Efun,
    lpc_array::LpcArray,
    lpc_mapping::LpcMapping,
    lpc_ref::{LpcRef, NULL},
    object_space::ObjectSpace,
    process::Process,
    program::Function,
    stm::{Effect, MergeOp, TxnHandle},
    task_context::{Caller, Loader, ObjectLookup, TaskContext},
};

/// An efun fired through a pointer: the object it runs as, and the
/// pointer's writer.
#[derive(Debug)]
struct Fired {
    owner: Arc<Process>,
    origin: Option<Arc<LpcPath>>,
}

const NO_CALLING_FRAME: &str = "an efun at a call site has its calling frame";

/// An efun's view of its call: its arguments, the object it runs as and
/// the calling frame, with no frame of its own.
#[derive(Debug)]
pub struct EfunContext<'task, const N: usize> {
    stack: &'task mut CallStack<N>,
    task_context: &'task TaskContext,

    /// The efun being called.
    efun: Efun,

    /// The argument values in call order, padded with type-aware defaults to the
    /// prototype's arity; a by-reference argument is its cell's value at
    /// the call.
    args: SmallVec<[LpcRef; 4]>,

    /// How many arguments the call passed.
    passed: usize,

    /// The calling instruction's list, where a by-reference cell is found;
    /// `None` for a fired efun.
    list: Option<ArgList>,

    /// `Some` when fired through a pointer; else the efun is the calling
    /// frame's.
    fired: Option<Fired>,

    /// Allow the user to take a snapshot of the callstack, for testing and
    /// debugging
    #[cfg(test)]
    pub snapshot: Option<CallStack<N>>,
}

impl<'task, const N: usize> EfunContext<'task, N> {
    /// A context for `efun` with no arguments, at a call site.
    pub fn new(
        stack: &'task mut CallStack<N>,
        task_context: &'task TaskContext,
        efun: Efun,
    ) -> Self {
        Self::build(stack, task_context, efun, SmallVec::new(), None, None)
    }

    /// The context for `efun`, called by the top frame's instruction with
    /// `list`: the values read now, a by-reference cell's with them.
    pub(crate) fn at_call(
        stack: &'task mut CallStack<N>,
        task_context: &'task TaskContext,
        efun: Efun,
        list: ArgList,
    ) -> Result<Self> {
        let caller = stack.current_frame()?;
        let txn = task_context.txn();
        let prototype = efun.prototype();
        let mut args = SmallVec::new();
        for arg in caller.function.args(list) {
            let i = args.len();
            let value = match *arg {
                Arg::Value(location) => {
                    if prototype.is_ref_param(i) {
                        return Err(caller.runtime_error(format!(
                            "argument {} of `{}` must be passed by reference",
                            i + 1,
                            prototype.name
                        )));
                    }
                    caller.get_location(txn, location)?.into_owned()
                }
                Arg::Ref(location) => {
                    if !prototype.is_ref_param(i) {
                        return Err(caller.runtime_error(format!(
                            "`{}` does not take argument {} by reference",
                            prototype.name,
                            i + 1
                        )));
                    }
                    let cell = caller.ref_cell(location)?;
                    txn.with(|t| t.read(cell).unwrap_or_else(|| txn.nil()))
                }
                Arg::Spread(location) => {
                    for (offset, value) in caller
                        .spread_elements(txn, location)?
                        .into_iter()
                        .enumerate()
                    {
                        if prototype.is_ref_param(i + offset) {
                            return Err(caller.runtime_error(format!(
                                "argument {} of `{}` must be passed by reference",
                                i + offset + 1,
                                prototype.name
                            )));
                        }
                        args.push(value);
                    }
                    continue;
                }
            };
            args.push(value);
        }
        Ok(Self::build(
            stack,
            task_context,
            efun,
            args,
            Some(list),
            None,
        ))
    }

    /// The context for `efun` fired through a pointer: `args` already
    /// resolved, run as `owner`, written by `origin`; the stack may be
    /// empty.
    pub(crate) fn fired(
        stack: &'task mut CallStack<N>,
        task_context: &'task TaskContext,
        efun: Efun,
        args: Vec<LpcRef>,
        owner: Arc<Process>,
        origin: Option<Arc<LpcPath>>,
    ) -> Self {
        let fired = Fired { owner, origin };
        Self::build(
            stack,
            task_context,
            efun,
            SmallVec::from_vec(args),
            None,
            Some(fired),
        )
    }

    fn build(
        stack: &'task mut CallStack<N>,
        task_context: &'task TaskContext,
        efun: Efun,
        args: SmallVec<[LpcRef; 4]>,
        list: Option<ArgList>,
        fired: Option<Fired>,
    ) -> Self {
        let passed = args.len();
        let mut args = args;
        let declared = usize::from(efun.prototype().arity.num_args);
        if args.len() < declared {
            args.extend((args.len()..declared).map(|i| {
                LpcRef::default_for(
                    efun.prototype()
                        .arg_types
                        .get(i)
                        .copied()
                        .unwrap_or(lpc_rs_core::lpc_type::LpcType::Mixed(false)),
                    task_context.txn().null_mode(),
                )
            }));
        }
        // Omitted results use the efun's declared return type.
        if let Some(frame) = stack.last_mut() {
            frame.registers[0] =
                LpcRef::default_for(efun.prototype().return_type, task_context.txn().null_mode());
        }
        Self {
            stack,
            task_context,
            efun,
            args,
            passed,
            list,
            fired,

            #[cfg(test)]
            snapshot: None,
        }
    }

    /// The efun's outcome with the call site on an error.
    pub(crate) fn finish(self, result: Result<()>) -> Result<()> {
        result.map_err(|e| e.or_span(self.call_site_span()))
    }

    /// The current LPC function's origin, or the fired efun's entry origin.
    pub(crate) fn call_origin(&self) -> CallOrigin {
        self.calling_frame().origin
    }

    /// The frame whose instruction called this efun.
    fn calling_frame(&self) -> &CallFrame {
        self.stack.last().expect(NO_CALLING_FRAME)
    }

    /// The frame whose code called this efun: the calling frame, or the one
    /// below it when the efun runs in an entry frame; none for a task entry.
    fn caller_frame(&self) -> Option<&CallFrame> {
        self.caller_index().and_then(|index| self.stack.get(index))
    }

    /// The index of `caller_frame`.
    fn caller_index(&self) -> Option<usize> {
        let top = self.stack.len().checked_sub(1)?;
        if self.stack.get(top)?.is_entry() {
            top.checked_sub(1)
        } else {
            Some(top)
        }
    }

    delegate! {
        to self.task_context {
            /// Get pointer to the current [`Config`] that's in-use
            pub fn config(&self) -> &Arc<Config>;

            /// Schedule a call out transactionally.
            pub fn schedule_call_out(
                &self,
                owner: &Arc<Process>,
                func_ref: LpcRef,
                delay: chrono::Duration,
                repeat: Option<chrono::Duration>,
            ) -> u64;

            /// Query a call out transactionally.
            pub fn query_call_out(&self, id: u64) -> Option<Vec<LpcRef>>;

            /// Query call outs transactionally, optionally restricting their owner.
            pub fn query_call_outs(&self, owner: Option<&Arc<Process>>) -> Vec<Vec<LpcRef>>;

            /// Cancel a call out transactionally.
            pub fn cancel_call_out(&self, id: u64) -> i64;
        }
    }

    /// Find or load the object `arg` names, resolved against the caller's
    /// directory. Loading is transactional: the master's `valid_load` is
    /// asked, a new object gets a cell write and deferred physical insert,
    /// and its initializer runs in a sub-task that joins this transaction; a
    /// throwing initializer undoes the insert instead of leaving it resident.
    pub async fn load_object(&self, arg: &str) -> Result<Arc<Process>> {
        let func = self.efun.name().to_string();
        let path = self
            .task_context
            .object_path(arg, self.in_game_cwd(), &func)
            .map_err(|e| e.with_span(self.call_site_span()))?;
        if let ObjectLookup::Found(proc) = self.find_object(&path) {
            return Ok(proc);
        }

        let loader = Loader {
            func,
            chain: self.chain(),
            program: self.calling_program(),
        };
        let process = self
            .task_context
            .compile_process(&path, &loader)
            .await
            .map_err(|e| self.loaded_from_here(e))?;

        self.task_context
            .insert_and_initialize(loader.callers(), &process)
            .await
            .map_err(|e| self.loaded_from_here(e))?;

        Ok(process)
    }

    /// An error from loading an object keeps its own location; the call
    /// site becomes a label, or the location when it had none.
    fn loaded_from_here(&self, e: LpcError) -> LpcError {
        let call_site = self.call_site_span();
        if e.span().is_some() {
            e.with_label("loaded from here", call_site)
        } else {
            e.with_span(call_site)
        }
    }

    /// The span of the instruction that called this efun; `None` for one
    /// fired as a task's entry.
    #[inline]
    pub fn call_site_span(&self) -> Option<Span> {
        self.caller_frame().and_then(CallFrame::current_debug_span)
    }

    /// The in-game directory of the object running this efun — its own,
    /// not the task entry's, so a room reached by `->` resolves its own exits.
    pub fn in_game_cwd(&self) -> PathBuf {
        self.task_context.in_game_cwd_of(self.process())
    }

    /// Place `result` where the caller reads it: its register 0. An int into
    /// an int register is a scalar store: the 16-byte enum move stalls on
    /// its own spill.
    #[inline(always)]
    pub fn return_efun_result(&mut self, result: LpcRef) {
        let frame = self.stack.last_mut().expect(NO_CALLING_FRAME);
        let slot = &mut frame.registers[0];
        match result {
            LpcRef::Int(value) => match slot {
                LpcRef::Int(x) => x.0 = value.0,
                _ => *slot = LpcRef::Int(value),
            },
            other => *slot = other,
        }
    }

    /// Write `value` back through by-reference argument `index` (0-based).
    /// The list index equals the argument index because no `Arg::Ref` follows
    /// a spread (the checker refuses one).
    pub(crate) fn write_ref(&self, index: RegisterSize, value: LpcRef) -> Result<()> {
        let cell = self.list.and_then(|list| {
            let caller = self.stack.last()?;
            match caller.function.args(list).get(usize::from(index)) {
                Some(&Arg::Ref(location)) => Some(caller.ref_cell(location)),
                _ => None,
            }
        });
        let Some(cell) = cell else {
            return Err(self.runtime_bug(format!(
                "argument {index} of `{}` is not a by-reference argument",
                self.efun.name()
            )));
        };
        let cell = cell?;
        self.txn().with(|t| t.write(cell, value));
        Ok(())
    }

    /// Mint `items` as an array in this efun's transaction.
    pub(crate) fn mint_array<I>(&self, items: I) -> LpcRef
    where
        I: IntoIterator<Item = LpcRef>,
    {
        let array = items.into_iter().collect::<LpcArray>();
        LpcRef::Array(self.txn().with(|t| t.mint_array(array)))
    }

    /// Mint `mapping` in this efun's transaction and return it from the efun.
    pub(crate) fn return_mapping(&mut self, mapping: LpcMapping) {
        let result = LpcRef::Mapping(self.txn().with(|t| t.mint_mapping(mapping)));
        self.return_efun_result(result);
    }

    /// Mint `items` as an array and return it from the efun.
    pub(crate) fn return_array<I>(&mut self, items: I)
    where
        I: IntoIterator<Item = LpcRef>,
    {
        let result = self.mint_array(items);
        self.return_efun_result(result);
    }

    /// Hand the calling frame `state`, the callbacks this efun still needs;
    /// the loop makes them and lands the answer in the frame's `r0`.
    pub(crate) fn continue_with(&mut self, state: Box<dyn Continuation>) {
        let span = self.call_site_span();
        let frame = self.stack.last_mut().expect(NO_CALLING_FRAME);
        debug_assert!(frame.pending.is_none(), "one pending call per frame");
        frame.pending = Some(Box::new(Pending::Efun(EfunContinuation {
            state,
            span,
            suspended: None,
            origin: (self.efun != Efun::evaluate).then_some(CallOrigin::Efun),
        })));
    }

    pub(crate) fn socket_offer(&self) -> Option<Arc<crate::interpreter::efun::sockets::Offer>> {
        self.stack
            .iter()
            .rev()
            .find_map(|frame| match frame.pending.as_deref() {
                Some(Pending::Efun(continuation)) => continuation.state.socket_offer().cloned(),
                _ => None,
            })
    }

    /// Resolve `path` against the current process's in-game directory.
    pub fn in_game_path(&self, path: &str) -> LpcPath {
        LpcPath::new_in_game(path, self.in_game_cwd(), &*self.config().lib_dir)
    }

    /// Read a call-out id argument: a non-int is a bug, a negative id an error.
    pub fn call_out_id(&self, i: usize, efun_name: &str) -> Result<u64> {
        let LpcRef::Int(idx) = self.arg(i) else {
            return Err(self.runtime_bug(format!("non-int call out ID sent to `{efun_name}`")));
        };
        if idx.0 < 0 {
            return Err(
                self.runtime_error(format!("invalid call out ID `{idx}` sent to `{efun_name}`"))
            );
        }
        Ok(idx.0 as u64)
    }

    /// A runtime error located at the instruction that called this efun.
    #[inline]
    pub fn runtime_error<T: AsRef<str>>(&self, msg: T) -> LpcError {
        LpcError::runtime(msg).with_span(self.call_site_span())
    }

    /// A runtime bug located at the instruction that called this efun.
    #[inline]
    pub fn runtime_bug<T: AsRef<str>>(&self, msg: T) -> LpcError {
        LpcError::runtime_bug(msg).with_span(self.call_site_span())
    }

    /// Argument `i` (0-based); one past the arity is a bug.
    #[inline]
    pub fn arg(&self, i: usize) -> &LpcRef {
        &self.args[i]
    }

    /// Argument `i` (0-based); `None` past the arguments.
    #[inline]
    pub fn try_arg(&self, i: usize) -> Option<&LpcRef> {
        self.args.get(i)
    }

    /// How many arguments the call passed.
    #[inline]
    pub fn arg_count(&self) -> usize {
        self.passed
    }

    /// The transaction this efun's task runs in.
    #[inline]
    pub(crate) fn txn(&self) -> &TxnHandle {
        self.task_context.txn()
    }

    /// The object space this efun's task commits into.
    #[inline]
    pub(crate) fn object_space(&self) -> &ObjectSpace {
        self.task_context.object_space()
    }

    /// Record a physical side effect on this efun's attempt.
    pub(crate) fn record_effect(&self, effect: Effect) {
        self.txn().with(|t| t.record_effect(effect));
    }

    /// Find an object by path, transactionally. Delegates to
    /// [`TaskContext::find_object`]; does not initialize or create.
    pub fn find_object(&self, path: &LpcPath) -> ObjectLookup {
        self.task_context.find_object(path)
    }

    /// Remove the passed [`Process`] from the object space, transactionally:
    /// drop its cell (so it reads back as absent to this attempt, and a
    /// concurrent reader of the cell conflicts and re-runs) and record a
    /// deferred physical removal applied at commit.
    #[inline]
    pub fn remove_process<P>(&self, process: P)
    where
        P: Into<Arc<Process>>,
    {
        let process = process.into();
        let key = self.object_space().process_key(&process);
        let var_id = *process
            .cell
            .get_or_init(|| self.object_space().cell_id(&key));
        let is_living = process.commands_enabled(self.txn());
        let environment = Process::environment_of(self.txn(), &process);
        forget_destruct(self.txn(), &process);
        self.txn()
            .with(|t| crate::interpreter::snooping::retire_object(t, &process));
        self.txn().with(|t| {
            self.task_context
                .global_state
                .sockets
                .retire_object(t, &process)
        });
        let connection = self
            .txn()
            .with(|t| t.read_connection(process.connection.id));
        if let Some(connection) = connection {
            self.txn().with(|t| t.bind_connection(&process, None));
            self.record_effect(Effect::Disconnect {
                connection,
                message: None,
            });
        }
        // A destructed verb object's parser rules go with it; without the
        // `parse_init()` gate every destruct would write `verb_rules`.
        if process.parser_ready.get().is_some() {
            VerbRules::new(self.task_context()).remove_owner(&process);
        }
        ActorRules::new(self.txn(), &process).clear();
        self.txn().with(|t| {
            t.drop_var(process.editor.id);
            t.remove_object(var_id, process.clone());
            t.mark_presence_changed();
            if process.is_clone() {
                let clones = process.image_in(t).program.clones.id;
                t.merge(
                    clones,
                    MergeOp::ArrayRemoveValue(LpcRef::from(Arc::downgrade(&process))),
                );
            }
            t.drop_var(process.position.livings.id);
            if let Some(env) = &environment {
                t.merge(
                    env.position.inventory.id,
                    MergeOp::ArrayRemoveValue(LpcRef::from(Arc::downgrade(&process))),
                );
                if is_living {
                    Process::unmark_living(t, &process, env);
                }
            }
            // A dying shadow leaves its chain.
            if process.shadow.ever_shadowing.load(Ordering::Acquire)
                && let Some(target) = Process::shadow_target_in(t, &process)
            {
                Process::detach_shadow(t, &process, &target);
            }
            // A dying target orphans its shadows.
            if process.shadow.ever_shadowed.load(Ordering::Acquire) {
                for shadow in Process::shadows_in(t, &process) {
                    t.write(shadow.shadow.shadowing.id, NULL);
                }
            }
            t.drop_var(process.shadow.shadows.id);
            t.drop_var(process.shadow.shadowing.id);
        });
        if self.object_space().is_system_key(&key) {
            self.txn()
                .with(|t| t.publish_system(self.task_context().object_space(), &process, false));
        } else {
            self.record_effect(Effect::RemoveObject {
                key,
                process: process.clone(),
            });
        }
        self.task_context.cancel_process_call_outs(&process);
    }

    /// The task context this efun runs in.
    #[inline]
    pub fn task_context(&self) -> &TaskContext {
        self.task_context
    }

    /// The callers that led here, nearest first — for a fired efun the
    /// frame that called the pointer, then every door crossed below it,
    /// then the task's chain — each with the function it called through
    /// from, where a frame is known.
    pub fn callers(&self) -> impl Iterator<Item = (&Arc<Process>, Option<&Arc<ProgramFunction>>)> {
        let firer = self
            .fired
            .as_ref()
            .and(self.caller_frame())
            .map(frame_caller);
        let crossers = self
            .caller_index()
            .into_iter()
            .flat_map(|index| self.stack.door_crossers(index))
            .map(frame_caller);
        let chain = Caller::links(&self.task_context.callers)
            .filter(|caller| caller.external)
            .map(|caller| (&caller.object, caller.function.as_ref()));
        firer.into_iter().chain(crossers).chain(chain)
    }

    /// The objects of [`callers`](Self::callers).
    pub fn previous_objects(&self) -> impl Iterator<Item = &Arc<Process>> {
        self.callers().map(|(object, _)| object)
    }

    /// Every calling frame, nearest first, followed by frames captured at task boundaries.
    pub fn calling_frames(
        &self,
    ) -> impl Iterator<Item = (&Arc<Process>, Option<&Arc<ProgramFunction>>)> {
        let skip =
            usize::from(self.fired.is_none() || self.stack.last().is_some_and(CallFrame::is_entry));
        let frames = self.stack.iter().rev().skip(skip).map(frame_caller);
        let chain = Caller::links(&self.task_context.callers)
            .map(|caller| (&caller.object, caller.function.as_ref()));
        // The initialization dispatcher only schedules global initializers and `create()`.
        frames
            .chain(chain)
            .filter(|(_, function)| !function.is_some_and(|f| f.name() == INIT_PROGRAM))
    }

    /// The chain a load or apply made by this efun is entered with.
    pub fn chain(&self) -> Arc<Caller> {
        let tail = self.task_context.callers.clone();
        let frames = self
            .caller_index()
            .map(|index| self.stack.chain(index, tail.clone()));
        match &self.fired {
            Some(fired) => Caller::link(fired.owner.clone(), frames.or(tail)),
            None => frames.expect(NO_CALLING_FRAME),
        }
    }

    /// The object this efun runs as: the pointer's owner when fired
    /// through one, else the calling frame's.
    #[inline]
    pub fn process(&self) -> &Arc<Process> {
        match &self.fired {
            Some(fired) => &fired.owner,
            None => &self.calling_frame().process,
        }
    }

    /// The defining file of the code that called this efun — the file that
    /// wrote the pointer when it was fired through one, else the calling
    /// frame's — as an in-game path with its extension
    /// (`/secure/master.c`); `NULL` when there is neither (an efun pointer
    /// fired as a task's entry). The `calling_program` efun answers the
    /// caller's file, not this one.
    pub(crate) fn calling_program(&self) -> LpcRef {
        let root = self.config().paths();
        self.calling_program_path().map_or_else(
            || self.txn().nil(),
            |path| LpcRef::from(root.source_name(path).to_string()),
        )
    }

    /// The source identity behind [`Self::calling_program`], before display formatting.
    pub(crate) fn calling_program_path(&self) -> Option<&LpcPath> {
        self.fired
            .as_ref()
            .and_then(|fired| fired.origin.as_deref())
            .or_else(|| {
                self.caller_frame()
                    .map(|frame| frame.function.prototype.filename.as_ref())
            })
    }

    /// An accessible inherited definition in the source scope that invoked this efun.
    pub(crate) fn lookup_inherited_function(
        &self,
        name: &str,
    ) -> Option<(Arc<FrameReceiver>, Function)> {
        let (namespace, name) = name.split_once("::").unwrap_or(("", name));
        let receiver = self
            .caller_frame()
            .filter(|frame| Arc::ptr_eq(&frame.process, self.process()))
            .map_or_else(
                || FrameReceiver::new(self.process().clone(), self.txn()),
                |frame| frame.receiver.clone(),
            );
        let program = &receiver.image.program;
        let scope = self.calling_program_path().unwrap_or(&program.filename);
        let scope = self.config().paths().program_path(scope);
        let function = program
            .lookup_inherited_function(&scope, namespace, name)?
            .clone();
        Some((receiver, function))
    }

    /// Get a reference to `this_player` from the context
    #[inline]
    pub fn this_player(&self) -> &ArcSwapAny<Option<Arc<Process>>> {
        &self.task_context.this_player
    }

    /// Get the current `chain_count` from the context.
    #[inline]
    pub fn chain_count(&self) -> u8 {
        self.task_context.chain_count
    }

    /// Return a clone of the current stack, for snapshotting
    #[cfg(test)]
    pub fn clone_stack(&self) -> CallStack<N> {
        self.stack.clone()
    }
}

/// A frame as a caller: its object and its function.
fn frame_caller(frame: &CallFrame) -> (&Arc<Process>, Option<&Arc<ProgramFunction>>) {
    (&frame.process, frame.lpc_function())
}

#[cfg(test)]
mod tests {
    use lpc_rs_core::lpc_type::LpcType;
    use lpc_rs_function_support::{
        function_prototype::FunctionPrototypeBuilder,
        program_function::{ProgramFunction, ProgramFunctionBuilder},
    };
    use lpc_rs_utils::lpc_string::LpcString;

    use super::*;
    use crate::{
        interpreter::{
            efun::Efun,
            program::ProgramBuilder,
            vm::{global_state::GlobalState, vm_op::VmOp},
        },
        test_support::test_config,
    };

    /// A fresh, uncommitted `EfunContext` whose call stack holds one real
    /// frame: `load_object` records the caller's debug span, so `frame()`
    /// must resolve.
    /// A `/caller` process with `function`'s frame on the stack.
    fn calling_frame(function: ProgramFunction) -> (TaskContext, CallStack<10>) {
        let (tx, _rx) = tokio::sync::mpsc::channel::<VmOp>(128);
        let global_state = GlobalState::new(test_config(), tx);
        let program = ProgramBuilder::default()
            .filename(LpcPath::in_game("/caller".into()))
            .build()
            .expect("program builder");
        let process = Arc::new(Process::new(program));
        let task_context = TaskContext::new(Arc::new(global_state), process.clone(), None);

        let frame = CallFrame::new(
            process,
            Arc::new(function),
            0 as RegisterSize,
            None::<&[crate::interpreter::stm::VarId]>,
            &crate::interpreter::stm::TxnHandle::default(),
        );
        let mut stack = CallStack::default();
        stack.push(frame).expect("push entry frame");

        (task_context, stack)
    }

    fn efun_context() -> (TaskContext, CallStack<10>) {
        let function = ProgramFunctionBuilder::default()
            .prototype(
                FunctionPrototypeBuilder::default()
                    .name("efun_test")
                    .filename(Arc::new(LpcPath::in_game("/caller".into())))
                    .return_type(LpcType::Void)
                    .build()
                    .expect("prototype builder"),
            )
            .build()
            .expect("function builder");
        calling_frame(function)
    }

    /// The arguments come from the calling frame's list: a register and a
    /// constant.
    #[test]
    fn at_call_reads_the_calling_frames_list() {
        use lpc_rs_asm::instruction::{Arg, ArgList};
        use lpc_rs_core::register::Register;
        use lpc_rs_function_support::constant::LpcConstant;

        let prototype = FunctionPrototypeBuilder::default()
            .name("caller")
            .filename(Arc::new(LpcPath::in_game("/caller".into())))
            .return_type(LpcType::Void)
            .build()
            .unwrap();
        let mut function = ProgramFunction::new(prototype, 1);
        function.constants = vec![LpcConstant::Int(5)];
        function.arg_lists = vec![vec![
            Arg::Value(Register(1).as_local()),
            Arg::Value(Register(0).as_constant()),
        ]];
        let (task_context, mut stack) = calling_frame(function);
        stack.last_mut().unwrap().registers[1] = LpcRef::from(7);

        let ctx =
            EfunContext::at_call(&mut stack, &task_context, Efun::implode, ArgList(0)).unwrap();

        assert_eq!(ctx.arg_count(), 2);
        assert_eq!(*ctx.arg(0), LpcRef::from(7));
        assert_eq!(*ctx.arg(1), LpcRef::from(5));
    }

    // `destruct` + re-create of a prototype, repeated in one transaction. The
    // removal is deferred to commit, so until then the physical map and the
    // committed world both still hold the destructed process; every
    // re-create must yield a distinct process identity (no resurrection from
    // either source), and a find with no intervening destruct returns the
    // same identity again. Object identity is only observable in Rust
    // (LPC `==` compares the weak handles, not the processes; a prototype's
    // `ObjectName` carries nothing to compare), so this asserts `Arc`
    // identity.
    #[tokio::test]
    async fn destruct_and_recreate_cycles_yield_fresh_objects() {
        let (mut task_context, mut stack) = efun_context();
        crate::test_support::permissive_master(&task_context.global_state.object_space).await;
        let live = crate::interpreter::stm::start_txn(&task_context.global_state.committer_tx)
            .await
            .unwrap();
        task_context.txn = crate::interpreter::stm::TxnHandle::new(
            crate::interpreter::stm::Transaction::new(live.inner.clone()),
        );
        let ctx = EfunContext::new(&mut stack, &task_context, Efun::this_object);

        let path = LpcPath::new_in_game(
            "/example",
            task_context.in_game_cwd_of(&task_context.process),
            &*test_config().lib_dir,
        );

        // Baseline: create once, and a second find (no destruct in between)
        // returns the same object.
        let p1 = ctx.load_object("/example").await.expect("first create");
        let ObjectLookup::Found(p1b) = ctx.find_object(&path) else {
            panic!("second find, no destruct, should be Found");
        };
        assert!(
            Arc::ptr_eq(&p1, &p1b),
            "find without a destruct returns the same object"
        );

        // Cycle 1: destruct + re-create. The re-created object must be a
        // distinct identity, even though the physical map and committed world
        // still hold `p1` (the effects haven't landed).
        ctx.remove_process(p1.clone());
        let p2 = ctx
            .load_object("/example")
            .await
            .expect("re-create after destruct");
        assert!(
            !Arc::ptr_eq(&p1, &p2),
            "re-created object must not resurrect the destructed one"
        );

        // Cycle 2: the same sequence again; all three identities distinct.
        ctx.remove_process(p2.clone());
        let p3 = ctx.load_object("/example").await.expect("second re-create");
        assert!(
            !Arc::ptr_eq(&p2, &p3) && !Arc::ptr_eq(&p1, &p3),
            "second re-create must be a fresh object, distinct from both predecessors"
        );

        // And a plain find (no destruct) after the cycles returns the live
        // (most recent) object's identity.
        let ObjectLookup::Found(p3b) = ctx.find_object(&path) else {
            panic!("find after the cycles, should be Found");
        };
        assert!(
            Arc::ptr_eq(&p3, &p3b),
            "find returns the live object's identity"
        );
    }

    /// A never-suspending efun answers the sync dispatcher; one that
    /// awaits is left to the async one.
    #[test]
    fn the_sync_dispatcher_runs_only_efuns_that_never_suspend() {
        use crate::interpreter::efun::call_efun_sync;

        let (task_context, mut stack) = efun_context();
        let mut ctx = EfunContext::new(&mut stack, &task_context, Efun::this_object);
        assert!(call_efun_sync(Efun::this_object, &mut ctx).is_some());
        assert!(call_efun_sync(Efun::clone_object, &mut ctx).is_none());
    }

    #[test]
    fn an_int_result_lands_in_the_calling_frames_register_zero() {
        let (task_context, mut stack) = efun_context();
        let mut ctx = EfunContext::new(&mut stack, &task_context, Efun::this_object);
        ctx.return_efun_result(LpcRef::from(7));
        drop(ctx);
        assert_eq!(stack.last().unwrap().registers[0], LpcRef::from(7));
    }

    #[test]
    fn an_int_result_replaces_a_register_holding_another_type() {
        let (task_context, mut stack) = efun_context();
        stack.last_mut().unwrap().registers[0] = LpcString::from("was a string").into();
        let mut ctx = EfunContext::new(&mut stack, &task_context, Efun::this_object);
        ctx.return_efun_result(LpcRef::from(true));
        drop(ctx);
        assert_eq!(stack.last().unwrap().registers[0], LpcRef::from(1));
    }

    #[test]
    fn a_non_int_result_lands_in_the_calling_frames_register_zero() {
        let (task_context, mut stack) = efun_context();
        let mut ctx = EfunContext::new(&mut stack, &task_context, Efun::this_object);
        ctx.return_efun_result(LpcString::from("result").into());
        drop(ctx);
        assert_eq!(
            stack.last().unwrap().registers[0],
            LpcRef::from(LpcString::from("result"))
        );
    }

    /// A fired efun with no LPC caller still has its entry frame: the result
    /// lands there, for `Ret` to hand to the task.
    #[test]
    fn a_fired_efuns_result_lands_in_its_entry_frame() {
        let (task_context, mut stack) = efun_context();
        let owner = stack.pop().unwrap().process.clone();
        stack
            .push(CallFrame::entry(
                owner.clone(),
                &crate::interpreter::stm::TxnHandle::default(),
            ))
            .unwrap();
        let mut ctx = EfunContext::fired(
            &mut stack,
            &task_context,
            Efun::this_object,
            vec![],
            owner,
            None,
        );
        ctx.return_efun_result(LpcRef::from(3));
        assert!(ctx.finish(Ok(())).is_ok());
        assert_eq!(stack.last().unwrap().registers[0], LpcRef::from(3));
    }

    #[test]
    fn write_ref_to_an_index_with_no_cell_is_a_runtime_bug() {
        let (task_context, mut stack) = efun_context();
        let ctx = EfunContext::new(&mut stack, &task_context, Efun::this_object);
        let err = ctx.write_ref(2, LpcRef::from(1)).unwrap_err().to_string();
        assert!(
            err.contains("argument 2 of `this_object` is not a by-reference argument"),
            "{err}"
        );
    }

    #[test]
    fn fired_efun_paths_use_the_owners_directory_and_keep_clone_identity() {
        let (task_context, mut stack) = efun_context();
        let owner = Arc::new(Process::new(
            ProgramBuilder::default()
                .filename(LpcPath::in_game("/zone/caller.c".into()))
                .build()
                .unwrap(),
        ));
        let ctx = EfunContext::fired(
            &mut stack,
            &task_context,
            Efun::clone_object,
            vec![],
            owner,
            Some(Arc::new(LpcPath::in_game("/writer/source.c".into()))),
        );
        for (path, expected) in [
            ("next#7", "/zone/next#7"),
            ("../room", "/room"),
            ("/other/file", "/other/file"),
        ] {
            assert_eq!(ctx.in_game_path(path).to_string(), expected);
        }
        assert!(ctx.in_game_path("next#7").is_clone());
    }

    /// The calling frame's file is the program.
    #[test]
    fn calling_program_is_the_file_of_the_calling_frame() {
        let (task_context, mut stack) = efun_context();
        let ctx = EfunContext::new(&mut stack, &task_context, Efun::this_object);
        assert_eq!(ctx.calling_program().as_str(), Some("/caller"));
    }

    /// An efun fired through a pointer runs as the pointer's owner and
    /// reports the pointer's writer, not the frame under it.
    #[test]
    fn a_fired_efun_is_the_owners_with_the_pointers_origin() {
        let (task_context, mut stack) = efun_context();
        let owner = Arc::new(Process::new(
            ProgramBuilder::default()
                .filename(LpcPath::in_game("/owner".into()))
                .build()
                .unwrap(),
        ));
        let origin = Arc::new(LpcPath::in_game("/writer.c".into()));
        let ctx = EfunContext::fired(
            &mut stack,
            &task_context,
            Efun::this_object,
            vec![],
            owner.clone(),
            Some(origin),
        );
        assert!(Arc::ptr_eq(ctx.process(), &owner));
        assert_eq!(ctx.calling_program().as_str(), Some("/writer.c"));
    }

    /// An efun fired as a task's entry has no LPC caller.
    #[test]
    fn calling_program_is_zero_without_an_lpc_frame() {
        let (task_context, mut stack) = efun_context();
        let owner = stack.pop().unwrap().process.clone();
        let ctx = EfunContext::fired(
            &mut stack,
            &task_context,
            Efun::this_object,
            vec![],
            owner,
            None,
        );
        assert!(ctx.calling_program().is_null());
    }

    #[tokio::test]
    async fn an_efun_fired_in_an_entry_frame_chains_its_owner_once() {
        use crate::{
            interpreter::{call_stack::CallStack, efun::Efun, task_context::Caller},
            test_support::run_prog,
        };
        let task = run_prog("int x;").await;
        let owner = task.context.process().clone();
        let mut stack = CallStack::<8>::default();
        stack
            .push(CallFrame::entry(
                owner.clone(),
                &crate::interpreter::stm::TxnHandle::default(),
            ))
            .unwrap();
        let ctx = EfunContext::fired(
            &mut stack,
            &task.context,
            Efun::from_name("intp").unwrap(),
            vec![],
            owner.clone(),
            None,
        );

        let chain = Some(ctx.chain());

        let objects: Vec<_> = Caller::objects(&chain).collect();
        assert_eq!(objects.len(), 1);
        assert!(Arc::ptr_eq(objects[0], &owner));
        assert_eq!(ctx.previous_objects().count(), 0);
        assert_eq!(ctx.call_site_span(), None);
    }
}
