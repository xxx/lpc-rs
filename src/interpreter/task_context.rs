use std::{
    future::Future,
    path::{Path, PathBuf},
    pin::Pin,
    sync::Arc,
};

use arc_swap::ArcSwapAny;
use chrono::Duration;
use lpc_rs_core::{LpcIntInner, lpc_path::LpcPath};
use lpc_rs_errors::{LpcError, Result, lpc_bug};
use lpc_rs_function_support::program_function::ProgramFunction;
use lpc_rs_utils::config::Config;
use thin_vec::ThinVec;
use tokio::sync::mpsc::Sender;

use crate::compile_time_config::{MAX_CALL_STACK_SIZE, MAX_TASK_CHAIN};
use crate::{
    compiler::{
        codegen::{tree_printer::TreePrinter, tree_walker::TreeWalker},
        source_reader::{SourceKind, SourceReader},
    },
    interpreter::{
        COMPILE_OBJECT, VALID_LOAD, VALID_WRITE,
        apply::{master_apply, report_warnings, valid_apply},
        call_frame::CallFrame,
        compile_gate::MasterGate,
        file_view::TransactionSourceReader,
        lpc_ref::LpcRef,
        object_space::ObjectSpace,
        process::Process,
        stm::{
            CallOutSchedule, TxnHandle, VarId, txn_find_object, txn_insert_process, txn_undo_insert,
        },
        task::Task,
        vm::{global_state::GlobalState, vm_op::VmOp},
    },
    util::process_builder::{analyze_in_context, compile_process_in_context},
};

/// The command a task is running: what `query_verb`, `query_command`, and
/// `notify_fail` read and write.
#[derive(Debug, Default)]
pub struct CommandState {
    /// The line `dispatch` is trying, after any `process_input` rewrite.
    pub line: String,
    /// The parser's matched phrase, or another command family's first word, as typed.
    pub verb_typed: String,
    /// What `query_verb()` returns for the rule being tried.
    pub verb_reported: String,
    /// The `notify_fail` argument (a string or a function pointer), set by
    /// the efun of the same name.
    pub notify_fail: Option<LpcRef>,
}

/// The task's final result, resettable between retry attempts.
#[derive(Debug)]
pub struct TaskResult {
    inner: std::sync::Mutex<Option<LpcRef>>,
}

impl TaskResult {
    pub fn new() -> Self {
        Self {
            inner: std::sync::Mutex::new(None),
        }
    }

    /// Set the result.
    pub fn set(&self, new_result: LpcRef) -> Result<()> {
        let mut g = self.inner.lock().unwrap();
        if g.is_some() {
            return Err(lpc_bug!("TaskResult::set result already set"));
        }
        *g = Some(new_result);
        Ok(())
    }

    /// Return a clone of the stored result. `LpcRef` is cheap to clone
    /// (small ints, or `Arc`/`Weak` payloads) and avoids borrow-checker handling
    /// on the hot path.
    pub fn get(&self) -> Option<LpcRef> {
        self.inner.lock().unwrap().clone()
    }

    pub fn into_inner(self) -> Option<LpcRef> {
        self.inner.into_inner().unwrap()
    }

    /// Clear the result (for a retry re-run).
    pub fn reset(&self) {
        *self.inner.lock().unwrap() = None;
    }
}

impl Default for TaskResult {
    fn default() -> Self {
        Self::new()
    }
}

/// The outcome of a transactional object lookup.
///
/// Implicit loading creates only on `NotCreated`; explicit `load_object`
/// and `compile_string` requests may recreate a `Removed` name.
#[derive(Debug)]
pub enum ObjectLookup {
    /// Live for this attempt, including bootstrap objects without a cell value.
    Found(Arc<Process>),
    /// This attempt destructed it.
    Removed,
    /// No object exists at the path in this attempt's view.
    NotCreated,
}

/// A caller captured at a task boundary, with local frames retained for
/// stack inspection and external calls marked for `previous_object`.
#[derive(Debug)]
pub struct Caller {
    /// The object that made the call.
    pub object: Arc<Process>,
    /// The function it called through from; `None` where the driver fired
    /// the call (a pointer, a command, an apply).
    pub function: Option<Arc<ProgramFunction>>,
    /// Whether this call contributes to `previous_object`.
    pub external: bool,
    /// The calling frames behind it, innermost first.
    pub rest: Callers,
}

/// A chain of [`Caller`]s; `None` where the driver stood.
pub type Callers = Option<Arc<Caller>>;

impl Caller {
    /// `object` in front of `rest`, no calling function known.
    pub fn link(object: Arc<Process>, rest: Callers) -> Arc<Self> {
        Arc::new(Self {
            object,
            function: None,
            external: true,
            rest,
        })
    }

    /// Capture `frame` in front of `rest`, marking whether its callee was external.
    pub fn link_frame(frame: &CallFrame, external: bool, rest: Callers) -> Arc<Self> {
        Arc::new(Self {
            object: frame.process.clone(),
            function: frame.lpc_function().cloned(),
            external,
            rest,
        })
    }

    /// The links of `chain`, innermost first.
    pub fn links(chain: &Callers) -> impl Iterator<Item = &Caller> {
        std::iter::successors(chain.as_deref(), |caller| caller.rest.as_deref())
    }

    /// The previous objects of `chain`, innermost first.
    pub fn objects(chain: &Callers) -> impl Iterator<Item = &Arc<Process>> {
        Self::links(chain)
            .filter(|caller| caller.external)
            .map(|caller| &caller.object)
    }
}

/// Who asks the master for a load: the efun or opcode, the object executing
/// it (with the chain behind it), and the defining file of its code (`0`
/// when there is none).
#[derive(Debug, Clone)]
pub struct Loader {
    /// The efun's name, or `"call_other"` for `->`.
    pub func: String,
    /// The object executing the load, and the chain behind it.
    pub chain: Arc<Caller>,
    /// The defining file of the calling code, or `0`.
    pub program: LpcRef,
}

impl Loader {
    /// The object executing the load.
    pub fn caller(&self) -> &Arc<Process> {
        &self.chain.object
    }

    /// The chain a task the load starts is entered with.
    pub fn callers(&self) -> Callers {
        Some(self.chain.clone())
    }
}

/// `arg` as an object path for `func`: resolved against `cwd` and confined
/// to the lib. An escape is `` <func>: `<arg>` is not a valid path ``, span-less;
/// the door adds its span.
pub(crate) fn confine_object_path(
    config: &Config,
    arg: &str,
    cwd: impl AsRef<Path>,
    func: &str,
) -> Result<LpcPath> {
    config
        .paths()
        .resolve(arg, cwd)
        .map(|path| path.input().clone())
        .map_err(|_| LpcError::runtime(format!("{func}: `{arg}` is not a valid path")))
}

/// A struct to carry context during the evaluation of a single [`Task`].
#[derive(Debug)]
pub struct TaskContext {
    /// The [`GlobalState`] from the [`Vm`](crate::interpreter::vm::Vm).
    pub global_state: Arc<GlobalState>,

    /// The [`Process`] that owns the function being
    /// called in this [`Task`].
    // TODO: this is not accurate in the case of some call_others, or function ptr calls,
    //       The process in the call frame is more accurate, and this probably should be removed.
    pub process: Arc<Process>,

    /// The scheduling object can differ from both the pointer owner and its receiver.
    pub(crate) call_out_owner: Option<Arc<Process>>,

    /// System identities and pinned permission code while preparing recompilation.
    pub(crate) system_view: Option<Arc<crate::interpreter::vm::system_recompile::SystemView>>,

    /// The final result of the original function that was called.
    pub result: TaskResult,

    /// The command giver, if there was one. This might be an NPC, or None.
    // TODO: put this into an Arc so it can shared more easily between multiple contexts.
    //       also make this Weak
    pub this_player: ArcSwapAny<Option<Arc<Process>>>,

    /// The command giver this task started with, which `set_this_player`
    /// never moves and `exec` moves with its connection: what
    /// `this_interactive` answers while it has a connection.
    pub entry_player: ArcSwapAny<Option<Arc<Process>>>,

    /// The upvalue_ptrs to populate the initial frame with, if any.
    pub upvalue_ptrs: Option<ThinVec<VarId>>,

    /// The number of this task in the current chain of Tasks. This is
    /// used to prevent infinite recursion among multiple Tasks.
    pub chain_count: u8,

    /// This task's transaction handle. Top-level tasks re-base it per
    /// attempt; sub-tasks adopt their caller's handle.
    pub(crate) txn: TxnHandle,

    /// Commands in progress, innermost last; shared by every clone of this
    /// context so a handler's `query_verb()` sees the dispatch that called it.
    pub(crate) command: Arc<parking_lot::Mutex<Vec<CommandState>>>,

    /// Calling frames captured at task boundaries, innermost first, with
    /// external calls marked for `previous_object`; `None` at a driver entry.
    pub callers: Callers,
}

impl TaskContext {
    /// Create a new [`TaskContext`]
    pub fn new<P>(
        global_state: Arc<GlobalState>,
        process: P,
        this_player: Option<Arc<Process>>,
    ) -> Self
    where
        P: Into<Arc<Process>>,
    {
        Self {
            global_state,
            process: process.into(),
            result: TaskResult::new(),
            call_out_owner: None,
            system_view: None,
            entry_player: ArcSwapAny::from(this_player.clone()),
            this_player: ArcSwapAny::from(this_player),
            upvalue_ptrs: None,
            chain_count: 0,
            txn: TxnHandle::default(),
            command: Arc::default(),
            callers: None,
        }
    }

    /// Set the process for an existing TaskContext
    pub fn with_process<P>(mut self, process: P) -> Self
    where
        P: Into<Arc<Process>>,
    {
        self.process = process.into();

        self
    }

    /// The context for a task nested under this one in `process`, entered
    /// through `callers`, one level deeper in the chain; an error past
    /// `MAX_TASK_CHAIN`.
    /// Capture cells belong to the entry function pointer and are not inherited.
    pub fn nested<P>(&self, callers: Callers, process: P) -> Result<Self>
    where
        P: Into<Arc<Process>>,
    {
        if self.chain_count >= MAX_TASK_CHAIN {
            return Err(LpcError::runtime(format!(
                "nested task depth of {MAX_TASK_CHAIN} exceeded"
            )));
        }
        let mut nested = self.clone().with_process(process);
        nested.upvalue_ptrs = None;
        nested.chain_count = self.chain_count + 1;
        nested.callers = callers;
        Ok(nested)
    }

    /// Find an object by path, transactionally: read the object's cell first
    /// (a cell read makes a concurrent create of this object conflict this
    /// transaction and re-run it), then fall back to the physical map for
    /// objects created outside this transaction (bootstrap, `clone_object`).
    /// Does not initialize or create (use `load_object` / the site's own
    /// create step for that).
    pub fn find_object(&self, path: &LpcPath) -> ObjectLookup {
        txn_find_object(self.txn(), self.object_space(), path)
    }

    /// `confine_object_path` under this context's config.
    pub fn object_path(&self, arg: &str, cwd: impl AsRef<Path>, func: &str) -> Result<LpcPath> {
        confine_object_path(self.config(), arg, cwd, func)
    }

    /// Compile an object loaded by path. `path` is confined already. When its
    /// source, `<key>.c`, exists it is compiled after `valid_load` hears it;
    /// a path with no source is put to the master's `compile_object` instead
    /// and becomes the answered blueprint's program under `path`. Either
    /// way the result is not inserted; a clone-suffixed path is never
    /// virtual.
    pub async fn compile_process(&self, path: &LpcPath, loader: &Loader) -> Result<Arc<Process>> {
        if path.is_clone() || self.source_exists(path).await {
            return self.compile_source_process(path, loader, None).await;
        }
        self.instantiate_virtual(path, loader).await
    }

    /// Whether `path`'s source is a file in this attempt's view of the lib.
    async fn source_exists(&self, path: &LpcPath) -> bool {
        let source = path.source_file();
        TransactionSourceReader(self.txn().clone())
            .kind(self.config().paths().source(&source).server())
            .await
            .is_ok_and(|kind| kind == SourceKind::File)
    }

    async fn authorize_source(
        &self,
        path: &LpcPath,
        loader: &Loader,
        supplied: bool,
    ) -> Result<()> {
        let source = self
            .config()
            .paths()
            .source_name(&path.source_file())
            .to_string();
        let args = [
            LpcRef::from(source),
            LpcRef::from(loader.func.as_str()),
            LpcRef::from(Arc::downgrade(loader.caller())),
            loader.program.clone(),
        ];
        if supplied && !valid_apply(self, loader.callers(), VALID_WRITE, &args).await? {
            return Err(LpcError::runtime(format!(
                "{}: permission denied",
                loader.func
            )));
        }
        if !valid_apply(self, loader.callers(), VALID_LOAD, &args).await? {
            return Err(LpcError::runtime(format!(
                "{}: permission denied",
                loader.func
            )));
        }
        Ok(())
    }

    /// Render checked source in this attempt without placing or initializing an object.
    pub(crate) fn syntax_tree<'a>(
        &'a self,
        path: &'a LpcPath,
        loader: &'a Loader,
        code: &'a str,
    ) -> Pin<Box<dyn Future<Output = Result<Vec<String>>> + Send + 'a>> {
        Box::pin(async move {
            self.authorize_source(path, loader, true).await?;
            let compiling = self.txn().time_compilation();
            let reader: Arc<dyn SourceReader> =
                Arc::new(TransactionSourceReader(self.txn().clone()));
            let (mut node, warnings) = analyze_in_context(
                self,
                path,
                code,
                MasterGate::new(self, loader.callers()),
                reader,
            )
            .await?;
            drop(compiling);
            report_warnings(self, loader.callers(), &path.source_file(), warnings).await?;
            let mut printer = TreePrinter::new();
            printer.visit_program(&mut node).await?;
            Ok(printer.into_lines())
        })
    }

    /// Compile supplied text or the attempt's source file after authorization, without insertion.
    pub(crate) fn compile_source_process<'a>(
        &'a self,
        path: &'a LpcPath,
        loader: &'a Loader,
        code: Option<&'a str>,
    ) -> Pin<Box<dyn Future<Output = Result<Arc<Process>>> + Send + 'a>> {
        Box::pin(async move {
            self.authorize_source(path, loader, code.is_some()).await?;
            let gate = MasterGate::new(self, loader.callers());
            let compiling = self.txn().time_compilation();
            let reader: Arc<dyn SourceReader> =
                Arc::new(TransactionSourceReader(self.txn().clone()));
            let (process, warnings) =
                compile_process_in_context(self, path, code, gate, reader).await?;
            drop(compiling);
            report_warnings(
                self,
                loader.callers(),
                &process.program(self.txn()).filename,
                warnings,
            )
            .await?;
            Ok(process)
        })
    }

    /// `path` resident, else its file compiled for `loader`, inserted and
    /// initialized in a nested task. Never `compile_object`: one level of
    /// indirection only.
    async fn load_file_process(&self, path: &LpcPath, loader: &Loader) -> Result<Arc<Process>> {
        match self.find_object(path) {
            ObjectLookup::Found(process) => Ok(process),
            ObjectLookup::Removed => Err(LpcError::runtime(format!(
                "{}: `{}` was destructed in this task",
                COMPILE_OBJECT,
                AsRef::<str>::as_ref(path)
            ))),
            ObjectLookup::NotCreated => {
                let process = self.compile_source_process(path, loader, None).await?;
                self.insert_and_initialize(loader.callers(), &process)
                    .await?;
                Ok(process)
            }
        }
    }

    /// A path with no source: the master's `compile_object` names a
    /// blueprint, and the result is that blueprint's program under `path`.
    /// The answer is a name, not a permission — the blueprint is loaded for
    /// `loader`, so `valid_load` still hears the requester. A declined ask
    /// fails as the missing file it is.
    async fn instantiate_virtual(&self, path: &LpcPath, loader: &Loader) -> Result<Arc<Process>> {
        let key = self.object_space().path_key(AsRef::<str>::as_ref(path));
        let args = [
            LpcRef::from(key.as_str()),
            LpcRef::from(loader.func.as_str()),
            LpcRef::from(Arc::downgrade(loader.caller())),
            loader.program.clone(),
        ];
        let Some(answer) = master_apply(self, loader.callers(), COMPILE_OBJECT, &args).await?
        else {
            return self.compile_source_process(path, loader, None).await;
        };
        let blueprint = match answer.as_str() {
            Some(name) => name.to_owned(),
            None if !answer.is_truthy(self.txn()) => {
                return self.compile_source_process(path, loader, None).await;
            }
            None => {
                return Err(LpcError::runtime(format!(
                    "{COMPILE_OBJECT}: expected a path, got {answer}"
                )));
            }
        };
        let blueprint = confine_object_path(self.config(), &blueprint, "/", COMPILE_OBJECT)?;
        let blueprint = self.load_file_process(&blueprint, loader).await?;
        if blueprint.program(self.txn()).pragmas.no_clone() {
            return Err(LpcError::runtime(format!(
                "{COMPILE_OBJECT}: {} has `#pragma no_clone` enabled, and so cannot be instantiated",
                blueprint.program(self.txn()).filename
            )));
        }
        Ok(Arc::new(Process::new_virtual(
            blueprint.program(self.txn()).clone(),
            key,
        )))
    }

    /// Insert an object transactionally: write its cell and record a deferred
    /// physical insert. The cell write is what makes the object usable within
    /// this transaction (and what concurrent readers conflict against); the
    /// effect is what places it in the physical map at commit.
    pub fn insert_process_transactional(&self, process: &Arc<Process>) {
        txn_insert_process(self.txn(), self.object_space(), process)
    }

    /// The one insert-and-initialize door every load site shares: insert
    /// `process` transactionally, then run its initializer in a nested task
    /// riding this attempt, entered through `callers`. Any failure — a
    /// refused nested task or a throwing initializer — leaves nothing under
    /// the object's key, and the error returns unchanged.
    pub async fn insert_and_initialize(
        &self,
        callers: Callers,
        process: &Arc<Process>,
    ) -> Result<()> {
        self.insert_and_initialize_with_args(callers, process, &[])
            .await
    }

    /// Insert an object and initialize it with arguments for its `create` hook.
    pub(crate) async fn insert_and_initialize_with_args(
        &self,
        callers: Callers,
        process: &Arc<Process>,
        args: &[LpcRef],
    ) -> Result<()> {
        // `nested` is resolved before the insert: a depth refusal here must
        // not leave an inserted, never-initialized object behind.
        let nested = self.nested(callers, process.clone())?;
        self.insert_process_transactional(process);
        if let Err(e) = Box::pin(Task::<MAX_CALL_STACK_SIZE>::initialize_process_with_args(
            nested, args,
        ))
        .await
        {
            self.txn()
                .with(|t| self.global_state.sockets.retire_object(t, process));
            txn_undo_insert(self.txn(), self.object_space(), process);
            return Err(e);
        }
        Ok(())
    }

    /// The one call-out interface: schedule a call out transactionally. The
    /// ID is minted from the per-VM counter (a physical read); the scheduling
    /// is a deferred effect.
    pub fn schedule_call_out(
        &self,
        owner: &Arc<Process>,
        func_ref: LpcRef,
        delay: Duration,
        repeat: Option<Duration>,
    ) -> u64 {
        let id = self.global_state.with_call_outs(|co| co.mint_id());
        let player = if self.config().call_out_preserve_player {
            self.this_player.load().as_ref().map(Arc::downgrade)
        } else {
            None
        };
        self.txn().with(|t| {
            t.record_call_out(CallOutSchedule {
                id,
                process: Arc::downgrade(owner),
                player,
                func_ref,
                delay,
                repeat,
            })
        });
        id
    }

    /// Query a call out transactionally: `(pending - shadow) ∪ (physical - shadow)`.
    /// Returns an owned 5-field array
    /// (`[object, function, ms remaining, ms repeat, id]`), or `None` when the ID is
    /// unknown or this attempt canceled it. The caller mints the result cell
    /// after the scan.
    pub fn query_call_out(&self, id: u64) -> Option<Vec<LpcRef>> {
        if self.txn().with(|t| t.is_cancelled_call_out(id)) {
            return None;
        }
        let pending = self
            .txn()
            .with(|t| t.pending_call_outs().iter().find(|s| s.id == id).cloned());
        let pending_view = pending.map(|s| {
            vec![
                s.process.clone().into(),
                s.func_ref,
                LpcRef::Int(s.delay.num_milliseconds().into()),
                LpcRef::Int(s.repeat.map(|d| d.num_milliseconds()).unwrap_or(0).into()),
                LpcRef::from(s.id as LpcIntInner),
            ]
        });
        if pending_view.is_some() {
            return pending_view;
        }
        self.global_state.with_call_outs(|co| {
            co.get_by_id(id).map(|call_out| {
                vec![
                    call_out.process().clone().into(),
                    call_out.func_ref.clone(),
                    LpcRef::Int(
                        call_out
                            .time_remaining()
                            .map(|d| d.num_milliseconds())
                            .unwrap_or(0)
                            .into(),
                    ),
                    LpcRef::Int(
                        call_out
                            .repeat_duration()
                            .map(|d| d.num_milliseconds())
                            .unwrap_or(0)
                            .into(),
                    ),
                    LpcRef::from(call_out.id as LpcIntInner),
                ]
            })
        })
    }

    /// Query call outs for `owner`, or every live owner when `None`, using
    /// the row format of [`TaskContext::query_call_out`].
    pub fn query_call_outs(&self, owner: Option<&Arc<Process>>) -> Vec<Vec<LpcRef>> {
        let mut out = Vec::new();
        let pending = self.txn().with(|t| t.pending_call_outs().to_vec());
        for s in pending {
            if self.txn().with(|t| t.is_cancelled_call_out(s.id)) {
                continue;
            }
            if let Some(p) = s.process.upgrade()
                && owner.is_none_or(|owner| Arc::ptr_eq(&p, owner))
                && p.is_live(self.txn())
            {
                out.push(vec![
                    Arc::downgrade(&p).into(),
                    s.func_ref,
                    LpcRef::Int(s.delay.num_milliseconds().into()),
                    LpcRef::Int(s.repeat.map(|d| d.num_milliseconds()).unwrap_or(0).into()),
                    LpcRef::from(s.id as LpcIntInner),
                ]);
            }
        }
        self.global_state.with_call_outs(|co| {
            for (_idx, call_out) in co.queue().iter() {
                if self.txn().with(|t| t.is_cancelled_call_out(call_out.id)) {
                    continue;
                }
                if let Some(p) = call_out.process().upgrade()
                    && owner.is_none_or(|owner| Arc::ptr_eq(&p, owner))
                    && p.is_live(self.txn())
                {
                    out.push(vec![
                        Arc::downgrade(&p).into(),
                        call_out.func_ref.clone(),
                        LpcRef::Int(
                            call_out
                                .time_remaining()
                                .map(|d| d.num_milliseconds())
                                .unwrap_or(0)
                                .into(),
                        ),
                        LpcRef::Int(
                            call_out
                                .repeat_duration()
                                .map(|d| d.num_milliseconds())
                                .unwrap_or(0)
                                .into(),
                        ),
                        LpcRef::from(call_out.id as LpcIntInner),
                    ]);
                }
            }
            out
        })
    }

    /// Cancel a call out transactionally. One tier: pending entries drop
    /// from the attempt; committed entries get a deferred removal plus the
    /// shadow. Returns the milliseconds left, or -1 if unknown.
    pub fn cancel_call_out(&self, id: u64) -> i64 {
        if self.txn().with(|t| t.is_cancelled_call_out(id)) {
            return -1;
        }
        if let Some(ms) = self.txn().with(|t| t.cancel_pending_call_out(id)) {
            return ms;
        }
        let remaining = self.global_state.with_call_outs(|co| {
            co.get_by_id(id).map(|call_out| {
                call_out
                    .time_remaining()
                    .map(|d| d.num_milliseconds())
                    .unwrap_or(0)
            })
        });
        match remaining {
            Some(ms) => {
                self.txn().with(|t| t.cancel_committed_call_out(id));
                ms
            }
            None => -1,
        }
    }

    /// Cancel all call outs owned by this exact process when the attempt commits.
    pub(crate) fn cancel_process_call_outs(&self, owner: &Arc<Process>) {
        let weak = Arc::downgrade(owner);
        self.global_state.with_call_outs(|calls| {
            let ids = calls
                .queue()
                .iter()
                .filter_map(|(_, call)| call.process().ptr_eq(&weak).then_some(call.id));
            self.txn().with(|t| t.cancel_process_call_outs(owner, ids));
        });
    }

    /// The in-game directory of `process`'s name (lib root stripped): what
    /// its relative object paths resolve against.
    pub fn in_game_cwd_of(&self, process: &Process) -> PathBuf {
        self.config()
            .paths()
            .object_name(&LpcPath::in_game(process.cwd()))
            .as_str()
            .into()
    }

    /// Update the context's `result` with the passed [`LpcRef`]
    #[inline]
    pub fn set_result(&self, new_result: LpcRef) -> Result<()> {
        self.result.set(new_result)
    }

    /// Consume this context, and return its `result` field.
    #[inline]
    pub fn into_result(self) -> Option<LpcRef> {
        self.result.into_inner()
    }

    /// Return the [`Config`] used for the task
    #[inline]
    pub fn config(&self) -> &Arc<Config> {
        &self.global_state.config
    }

    /// Resolve the simul-efun object in this attempt.
    #[inline]
    pub fn simul_efuns(&self) -> Option<Arc<Process>> {
        if let Some(view) = &self.system_view {
            return view.simul.clone();
        }
        let path = self.config().simul_efun_source()?;
        if !self.txn.joinable() {
            return crate::util::get_simul_efuns(self.config(), self.object_space());
        }
        match self.find_object(&path) {
            ObjectLookup::Found(p) => Some(p),
            _ => None,
        }
    }

    pub(crate) fn authority_context(&self) -> std::borrow::Cow<'_, Self> {
        let Some(view) = &self.system_view else {
            return std::borrow::Cow::Borrowed(self);
        };
        let mut ctx = self.clone();
        ctx.txn = ctx.txn.with_authority(view.authority.clone());
        std::borrow::Cow::Owned(ctx)
    }

    /// Resolve the authorizing master in this attempt.
    pub fn master_object(&self) -> Option<Arc<Process>> {
        if let Some(view) = &self.system_view {
            return Some(view.master.clone());
        }
        if !self.txn.joinable() {
            return self.object_space().master_object();
        }
        let path = LpcPath::new_in_game(
            self.config().master_object.as_str(),
            "/",
            &*self.config().lib_dir,
        );
        match self.find_object(&path) {
            ObjectLookup::Found(p) => Some(p),
            _ => None,
        }
    }

    /// Return the [`Process`] that the task roots from.
    /// This *does not* change over the life of the task.
    #[inline]
    pub fn process(&self) -> &Arc<Process> {
        &self.process
    }

    /// The transaction this task runs in.
    #[inline]
    pub(crate) fn txn(&self) -> &TxnHandle {
        &self.txn
    }

    /// Run `f` over the innermost command in progress, if any.
    pub(crate) fn with_command<R>(&self, f: impl FnOnce(Option<&mut CommandState>) -> R) -> R {
        let mut commands = self.command.lock();
        f(commands.last_mut())
    }

    /// Return the [`ObjectSpace`]
    #[inline]
    pub fn object_space(&self) -> &Arc<ObjectSpace> {
        &self.global_state.object_space
    }

    /// Get the final result of the Task that this context is for, if it's
    /// finished. Returns an owned clone (see [`TaskResult::get`]).
    #[inline]
    pub fn result(&self) -> Option<LpcRef> {
        self.result.get()
    }

    /// Clear the result so a retry re-run can record a fresh one.
    #[inline]
    pub fn reset(&self) {
        self.result.reset()
    }

    /// Drop every command in progress; a joiner shares its parent's stack and
    /// must never call this.
    #[inline]
    pub(crate) fn clear_commands(&self) {
        self.command.lock().clear();
    }

    /// Get the `tx` channel for this task
    #[inline]
    pub fn tx(&self) -> Sender<VmOp> {
        self.global_state.tx.clone()
    }

    /// Clone with an independent player slot, preserving the original entry player.
    pub(crate) fn clone_with_player(&self, player: Option<Arc<Process>>) -> Self {
        Self {
            global_state: self.global_state.clone(),
            process: self.process.clone(),
            result: TaskResult::new(),
            call_out_owner: self.call_out_owner.clone(),
            system_view: self.system_view.clone(),
            this_player: ArcSwapAny::from(player),
            entry_player: ArcSwapAny::from(self.entry_player.load_full()),
            upvalue_ptrs: self.upvalue_ptrs.clone(),
            chain_count: self.chain_count,
            // Cloning the handle shares the in-flight transaction.
            txn: self.txn.clone(),
            command: self.command.clone(),
            callers: self.callers.clone(),
        }
    }
}

impl Clone for TaskContext {
    fn clone(&self) -> Self {
        self.clone_with_player(self.this_player.load_full())
    }
}

#[cfg(test)]
mod tests {
    use lpc_rs_core::lpc_path::LpcPath;
    use tokio::sync::mpsc;

    use super::*;
    use crate::{
        interpreter::{lpc_ref::LpcRef, program::ProgramBuilder},
        test_support::test_config,
    };

    fn result_test_ctx() -> TaskContext {
        let program = ProgramBuilder::default()
            .filename(LpcPath::new_server("./tests/fixtures/code/foo/bar/baz.c"))
            .build()
            .unwrap();
        let process = Process::new(program);
        let (tx, _rx) = mpsc::channel(100);
        let global_state = GlobalState::new(test_config(), tx);
        TaskContext::new(Arc::new(global_state), process, None)
    }

    #[test]
    fn result_set_get_reset_cycle() {
        let c = result_test_ctx();
        assert!(c.result().is_none());
        c.set_result(LpcRef::from(7i64)).unwrap();
        assert_eq!(c.result(), Some(LpcRef::from(7i64)));
        c.reset();
        assert!(c.result().is_none());
        c.set_result(LpcRef::from(8i64)).unwrap();
        assert_eq!(c.result(), Some(LpcRef::from(8i64)));
    }

    #[test]
    #[should_panic(expected = "already set")]
    fn result_double_set_is_a_bug() {
        let c = result_test_ctx();
        c.set_result(LpcRef::from(1i64)).unwrap();
        c.set_result(LpcRef::from(2i64)).unwrap();
    }

    #[test]
    fn cloned_player_changes_preserve_the_parent_and_entry_player() {
        let parent = result_test_ctx();
        let entering_player = parent.process.clone();
        let selected_player = result_test_ctx().process;
        parent.this_player.store(Some(entering_player.clone()));
        parent.entry_player.store(Some(entering_player.clone()));

        let scoped = parent.clone_with_player(Some(selected_player.clone()));
        let nested = scoped.clone();
        scoped.this_player.store(None);

        assert!(Arc::ptr_eq(
            &parent.this_player.load_full().unwrap(),
            &entering_player
        ));
        assert!(Arc::ptr_eq(
            &nested.this_player.load_full().unwrap(),
            &selected_player
        ));
        assert!(Arc::ptr_eq(
            &scoped.entry_player.load_full().unwrap(),
            &entering_player
        ));
        assert!(Arc::ptr_eq(
            &nested.entry_player.load_full().unwrap(),
            &entering_player
        ));
    }

    #[test]
    fn cloned_null_player_preserves_entry_without_inheriting_later_changes() {
        let parent = result_test_ctx();
        let entering_player = parent.process.clone();
        parent.this_player.store(Some(entering_player.clone()));
        parent.entry_player.store(Some(entering_player.clone()));

        let scoped = parent.clone_with_player(None);
        parent.this_player.store(Some(result_test_ctx().process));
        parent.entry_player.store(None);

        assert!(scoped.this_player.load_full().is_none());
        assert!(Arc::ptr_eq(
            &scoped.entry_player.load_full().unwrap(),
            &entering_player
        ));
    }

    #[test]
    fn test_in_game_cwd_of() {
        let config = test_config();
        let program = ProgramBuilder::default()
            .filename(LpcPath::new_server("./tests/fixtures/code/foo/bar/baz.c"))
            .build()
            .unwrap();
        let process = Process::new(program);
        let (tx, _rx) = mpsc::channel(100);
        let global_state = GlobalState::new(config, tx);
        let context = TaskContext::new(Arc::new(global_state), process, None);

        assert_eq!(
            context.in_game_cwd_of(&context.process).to_str().unwrap(),
            "/foo/bar"
        );
    }
    #[test]
    fn consuming_results_preserves_empty_and_completed_values() {
        assert_eq!(TaskResult::new().into_inner(), None);
        let result = TaskResult::new();
        result.set(37.into()).unwrap();
        assert_eq!(result.into_inner(), Some(LpcRef::from(37)));

        assert_eq!(result_test_ctx().into_result(), None);
        let context = result_test_ctx();
        context.set_result(53.into()).unwrap();
        assert_eq!(context.into_result(), Some(LpcRef::from(53)));
    }

    #[test]
    fn system_object_lookup_respects_fresh_contexts_and_attempt_removals() {
        use crate::interpreter::stm::{Committer, Transaction};
        use lpc_rs_utils::config::ConfigBuilder;

        let config = ConfigBuilder::default()
            .simul_efun_file("/secure/simul_efuns.c")
            .build()
            .unwrap();
        let object = |filename: LpcPath| {
            Arc::new(Process::new(
                ProgramBuilder::default()
                    .filename(filename)
                    .build()
                    .unwrap(),
            ))
        };
        let simul = object(config.simul_efun_source().unwrap());
        let master = object(LpcPath::new_in_game(
            config.master_object.as_str(),
            "/",
            &*config.lib_dir,
        ));
        let (tx, _rx) = mpsc::channel(1);
        let global = Arc::new(GlobalState::new(config, tx));
        let cells = [&simul, &master].map(|process| {
            ObjectSpace::insert_process_physical(&global.object_space, process.clone());
            global
                .object_space
                .cell_id(&global.object_space.process_key(process))
        });
        let mut context = TaskContext::new(global, master.clone(), None);
        assert!(!context.txn.joinable());
        assert!(Arc::ptr_eq(&context.simul_efuns().unwrap(), &simul));
        assert!(Arc::ptr_eq(&context.master_object().unwrap(), &master));

        context.txn = TxnHandle::new(Transaction::new(Committer::new().snapshot_clone()));
        context.txn.with(|txn| {
            for cell in cells {
                txn.drop_var(cell);
            }
        });
        assert!(context.simul_efuns().is_none());
        assert!(context.master_object().is_none());
    }

    #[test]
    fn clearing_commands_discards_shared_scopes_without_resetting_the_result() {
        let context = result_test_ctx();
        let nested = context.clone();
        context.command.lock().extend([
            CommandState {
                verb_reported: "look".into(),
                ..CommandState::default()
            },
            CommandState {
                verb_reported: "get".into(),
                ..CommandState::default()
            },
        ]);
        assert_eq!(
            nested.with_command(|command| command.map(|command| command.verb_reported.clone())),
            Some("get".into())
        );
        context.set_result(7.into()).unwrap();
        context.clear_commands();
        assert!(context.with_command(|command| command.is_none()));
        assert!(nested.with_command(|command| command.is_none()));
        assert_eq!(context.result(), Some(LpcRef::from(7)));
    }
}
