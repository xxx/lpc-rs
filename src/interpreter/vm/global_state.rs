use std::{sync::Arc, thread::JoinHandle, time::Duration};

use lpc_rs_errors::{Result, lpc_error};
use lpc_rs_utils::config::Config;
use parking_lot::RwLock;
use tokio::sync::mpsc::Sender;
use tracing::{instrument, trace};

use crate::interpreter::program::Function;
use crate::{
    compile_time_config::MAX_CALL_STACK_SIZE,
    interpreter::{
        call_origin::CallOrigin,
        call_outs::CallOuts,
        function_type::{function_address::FunctionAddress, function_ptr::FunctionPtr},
        lpc_ref::LpcRef,
        object_space::ObjectSpace,
        process::Process,
        stm::{
            self, CommitProtocol, CommittedReader, Committer, CommitterStats, GcPassReply,
            Snapshot, WorldRoot, gc_pass, resolve_pointer_call,
        },
        task::{Task, apply_function::report_runtime_error, task_template::TaskTemplate},
        task_context::{Caller, TaskContext},
        vm::vm_op::VmOp,
    },
};

/// A stored function pointer resolved and ready to run: the context carries
/// the receiver, the command giver, and the pointer's captures.
pub struct PreparedCall {
    pub context: TaskContext,
    pub function: Function,
    pub args: Vec<LpcRef>,
    entry: crate::interpreter::task::SeedEntry,
}

impl PreparedCall {
    /// Mark a scheduled callback before constructing its retryable entry.
    pub(crate) fn for_call_out(mut self, player: Option<std::sync::Weak<Process>>) -> Self {
        if let crate::interpreter::task::SeedEntry::Callback {
            origin,
            call_out_player,
            ..
        } = &mut self.entry
        {
            *origin = CallOrigin::CallOut;
            *call_out_player = player;
        }
        self
    }

    /// Run the callback, resolving named targets anew and retaining anonymous code.
    pub async fn execute(self, timeout_ms: u64) -> Result<()> {
        use crate::interpreter::task::{SeedArg, TaskSeed};
        let seed = TaskSeed {
            process: self.context.process.clone(),
            entry: self.entry,
            args: self.args.into_iter().map(SeedArg::Value).collect(),
            initializes: false,
        };
        let mut task = Task::<MAX_CALL_STACK_SIZE>::new(self.context);
        task.timed_eval_seed(seed, timeout_ms).await
    }
}

/// A type for globally-shared state that every [`Task`] will need access to.
#[derive(Debug)]
#[readonly::make]
pub struct GlobalState {
    /// Our object space, which stores all of the system objects (masters and clones)
    pub object_space: Arc<ObjectSpace>,

    /// The [`Config`] that's in use for this [`Vm`](crate::interpreter::vm::Vm)
    pub config: Arc<Config>,

    /// Enqueued call outs
    call_outs: RwLock<CallOuts>,

    /// The channel used to send [`VmOp`]s to the [`Vm`](crate::interpreter::vm::Vm)
    pub tx: Sender<VmOp>,

    /// Sender to this state's single committer thread.
    pub(crate) committer_tx: flume::Sender<CommitProtocol>,

    /// Handle to the committer thread.
    committer_handle: Option<JoinHandle<Snapshot>>,

    /// Shared execution and retry policy for every owning task.
    pub(crate) attempt_runner: Arc<stm::AttemptRunner>,

    /// When this state was built; MSSP's `UPTIME`.
    pub booted_at: std::time::SystemTime,

    /// Monotonic startup time for elapsed VM uptime.
    pub(crate) started_at: std::time::Instant,

    /// Every live connection; the loop registers and removes itself.
    pub registry: crate::interpreter::vm::binding::Registry,

    pub(crate) gc_requests: super::gc_requests::GcRequests,

    pub(crate) updates: super::object_update::Updates,

    /// Pure compiled patterns shared by regex efuns, outside transactional state.
    pub(crate) regex_cache: super::regex_cache::RegexCache,

    pub(crate) editor_saves: stm::VarId,

    /// Transactional native TCP resources; physical transport is attached separately.
    pub sockets: crate::interpreter::sockets::Sockets,
}

impl GlobalState {
    pub fn new<C>(config: C, tx: Sender<VmOp>) -> Self
    where
        C: Into<Arc<Config>>,
    {
        let conf = config.into();
        let (committer_tx, commit_watch, committer_handle) = Self::spawn_committer(&conf);
        let object_space = Arc::new(ObjectSpace::new(conf.clone()));
        object_space.set_committer(committer_tx.clone());

        let attempt_runner = Arc::new(stm::AttemptRunner::new(
            committer_tx.clone(),
            Some(commit_watch),
        ));
        let sockets = crate::interpreter::sockets::Sockets::new(&conf);
        Self {
            object_space,
            config: conf,
            call_outs: RwLock::new(CallOuts::new(tx.clone())),
            tx,
            committer_tx,
            committer_handle: Some(committer_handle),
            attempt_runner,
            booted_at: std::time::SystemTime::now(),
            started_at: std::time::Instant::now(),
            registry: Default::default(),
            gc_requests: Default::default(),
            updates: Default::default(),
            regex_cache: Default::default(),
            editor_saves: stm::VarId::new(),
            sockets,
        }
    }

    /// Spawn a committer thread; return its sender, watermark subscription,
    /// and join handle.
    fn spawn_committer(
        config: &Config,
    ) -> (
        flume::Sender<CommitProtocol>,
        tokio::sync::watch::Receiver<stm::Version>,
        JoinHandle<Snapshot>,
    ) {
        let (tx, rx) = flume::unbounded();
        let committer_tx = tx.clone();
        let committer = Committer::with_config(config);
        let commit_watch = committer.commit_watch();
        let handle = std::thread::Builder::new()
            .name("stm-committer".into())
            .spawn(move || committer.run(committer_tx, rx))
            .expect("failed to spawn committer thread");
        (tx, commit_watch, handle)
    }

    /// A state whose committer rejects its first `rejections` commits.
    #[cfg(test)]
    pub(crate) fn new_rejecting(config: Arc<Config>, tx: Sender<VmOp>, rejections: usize) -> Self {
        let mut state = Self::new(config, tx);
        state.close_committer();
        if let Some(handle) = state.committer_handle.take() {
            let _ = handle.join();
        }
        let (committer_tx, rx) = flume::unbounded();
        let loop_tx = committer_tx.clone();
        let committer = Committer::with_config(&state.config);
        state.attempt_runner = Arc::new(stm::AttemptRunner::new(
            committer_tx.clone(),
            Some(committer.commit_watch()),
        ));
        let handle =
            std::thread::spawn(move || committer.run_with_rejections(loop_tx, rx, rejections));
        state.committer_tx = committer_tx;
        state.object_space.set_committer(state.committer_tx.clone());
        state.committer_handle = Some(handle);
        state
    }

    #[cfg(test)]
    pub(crate) fn set_attempt_runner(&mut self, runner: Arc<stm::AttemptRunner>) {
        self.attempt_runner = runner;
    }

    /// Tell the committer to shut down. Idempotent: the committer exits on
    /// the first `Close`; later sends just fail (channel closed).
    pub fn close_committer(&self) {
        let _ = self.committer_tx.send(CommitProtocol::Close);
    }

    /// The committer's lifetime commit totals (commits/conflicts/errors),
    /// for benches and tooling.
    pub async fn committer_stats(&self) -> Result<CommitterStats> {
        stm::committer_stats(&self.committer_tx).await
    }

    /// The committer channel's current backlog.
    pub fn committer_queue_len(&self) -> usize {
        self.committer_tx.len()
    }

    /// The attempt loop's lifetime totals; for bench measurement and
    /// tooling, not the hot path.
    pub fn attempt_telemetry(&self) -> stm::AttemptTelemetrySnapshot {
        self.attempt_runner.telemetry()
    }

    /// Resolve `ptr` for a call started outside any task (`call_out`,
    /// `input_to`) with `passed` arguments, initializing the receiver if needed
    /// with `this_player` as the command giver.
    /// `Ok(None)`: the receiver has no such function, or its initializer
    /// failed and the error was already reported.
    pub async fn prepare_function_ptr(
        self: &Arc<Self>,
        ptr: &FunctionPtr,
        passed: &[LpcRef],
        this_player: Option<Arc<Process>>,
    ) -> Result<Option<PreparedCall>> {
        self.prepare_callback(ptr, passed, this_player, None).await
    }

    pub(super) async fn prepare_callback(
        self: &Arc<Self>,
        ptr: &FunctionPtr,
        passed: &[LpcRef],
        this_player: Option<Arc<Process>>,
        call_out_owner: Option<&Arc<Process>>,
    ) -> Result<Option<PreparedCall>> {
        // The context only needs a live object to sit in until the receiver is known.
        let seat = ptr.owner.upgrade().or_else(|| match &ptr.address {
            FunctionAddress::Local(receiver, _) => receiver.upgrade(),
            _ => None,
        });
        let Some(seat) = seat else {
            return Err(lpc_error!(
                "attempted to call a function pointer whose owner is destructed: {}",
                ptr
            ));
        };
        let Some(resolved) = resolve_pointer_call(
            self,
            ptr,
            passed,
            seat.clone(),
            this_player.clone(),
            call_out_owner.map(Arc::as_ref),
        )
        .await?
        else {
            return Ok(None);
        };

        // A pointer the driver fires is called by its owner.
        let owner = Arc::downgrade(&seat);
        let callers = Some(Caller::link(seat, None));
        let process = &resolved.process;
        if !self.is_initialized(process) {
            let template = TaskTemplate::from(self.clone());
            template.set_this_player(this_player.clone());
            let mut ctx = template.into_task_context(process.clone());
            ctx.callers = callers.clone();
            ctx.call_out_owner = call_out_owner.cloned();
            if let Err(e) = Task::<MAX_CALL_STACK_SIZE>::initialize_process(ctx).await {
                let template = TaskTemplate::from(self.clone());
                report_runtime_error(&e, Some(process.clone()), template).await;
                return Ok(None);
            }
        }

        let mut template = TaskTemplate::from(self.clone());
        template.set_this_player(this_player);
        template.upvalue_ptrs = Some(ptr.upvalue_ptrs.clone());
        let mut context = template.into_task_context(process.clone());
        context.callers = callers;
        context.call_out_owner = call_out_owner.cloned();
        Ok(Some(PreparedCall {
            context,
            entry: crate::interpreter::task::SeedEntry::Callback {
                function: resolved.function.clone(),
                origin: CallOrigin::Driver,
                call_out_player: None,
                owner,
                simul: match &ptr.address {
                    FunctionAddress::SimulEfun(name) => Some(name.to_string()),
                    _ => None,
                },
                local: match &ptr.address {
                    FunctionAddress::Local(_, function) => Some(function.clone()),
                    _ => None,
                },
                name: match &ptr.address {
                    FunctionAddress::Dynamic(_) => Some(resolved.function.name().to_string()),
                    FunctionAddress::Efun(name) if name.as_str() == "call_other" => {
                        Some(resolved.function.name().to_string())
                    }
                    _ => None,
                },
            },
            function: resolved.function,
            args: resolved.args,
        }))
    }

    /// One GC pass, atomic on the committer: mark the world from the live
    /// objects and the queued call-outs, then reclaim every var the walk did
    /// not reach.
    ///
    /// # Precondition
    ///
    /// The committer must be **quiescent** — a non-quiescent call is refused
    /// (`Ok(Err(_))`) rather than blocked: a concurrent task at a GC point is
    /// a caller bug.
    #[instrument(skip_all)]
    pub async fn gc(&self) -> Result<GcPassReply> {
        let mut roots: Vec<WorldRoot> = self
            .object_space
            .all_cell_ids()
            .into_iter()
            .map(WorldRoot::Var)
            .collect();
        // Bootstrap objects can have no committed path cell.
        self.object_space
            .live_processes()
            .into_iter()
            .for_each(|process| roots.push(WorldRoot::Process(process)));
        self.with_call_outs(|co| {
            for (_, call_out) in co.queue() {
                roots.push(WorldRoot::Ref(call_out.func_ref.clone()));
            }
        });

        if let Some(cell) = self.sockets.root() {
            roots.push(WorldRoot::Var(cell));
        }

        gc_pass(&self.committer_tx, roots).await
    }

    /// Run a GC pass at the next quiet moment: a refused pass (attempts in
    /// flight) is retried up to `retries` times, `delay` apart, then the
    /// committer's refusal is returned. A failed pass is not retried.
    pub async fn gc_when_quiet(&self, retries: u32, delay: Duration) -> Result<GcPassReply> {
        let mut attempt = 0;
        loop {
            match self.gc().await? {
                Err(refused) if attempt < retries => {
                    trace!("gc pass deferred: {refused}");
                    attempt += 1;
                    tokio::time::sleep(delay).await;
                }
                outcome => return Ok(outcome),
            }
        }
    }

    pub fn with_call_outs<F, R>(&self, f: F) -> R
    where
        F: FnOnce(&CallOuts) -> R,
    {
        f(&self.call_outs.read())
    }

    /// The call-out queue's lock, for flushing deferred scheduling effects
    /// (the flush needs a `&RwLock`, not a closure, because it spans awaits).
    pub(crate) fn call_outs(&self) -> &RwLock<CallOuts> {
        &self.call_outs
    }

    pub fn with_call_outs_mut<F, R>(&self, f: F) -> R
    where
        F: FnOnce(&mut CallOuts) -> R,
    {
        f(&mut self.call_outs.write())
    }
}

impl Drop for GlobalState {
    fn drop(&mut self) {
        // Send `Close` so the committer exits even if our sender were the
        // last one (it isn't — the committer holds a clone — but `Close`
        // makes the exit deterministic rather than relying on channel
        // close), then join so we never leak the thread. `let _ =` on the
        // join: a panicked committer (which shouldn't happen — `run`/
        // `process` don't panic) must not take the drop of the whole
        // interpreter state with it.
        self.close_committer();
        if let Some(handle) = self.committer_handle.take() {
            let _ = handle.join();
        }
    }
}

#[cfg(test)]
mod tests {
    use std::sync::Arc;

    use super::*;
    use crate::{
        interpreter::{
            function_type::{
                function_address::FunctionAddress,
                function_ptr::{FunctionPtrBuilder, ResolvedCall},
            },
            lpc_ref::LpcRef,
            object_space::ObjectSpace,
            process::Process,
            stm::{
                CommittedReader, Transaction, TxnHandle, commit_changeset, flush_effects,
                resolve_pointer_call, start_txn,
            },
        },
        test_support::{permissive_master, test_config},
        util::process_builder::{compile_process_from_code, process_insert_and_initialize_program},
    };
    use thin_vec::thin_vec;
    use ustr::ustr;

    #[tokio::test]
    async fn uptime_is_independent_of_the_wall_clock_startup_timestamp() {
        let (tx, _rx) = tokio::sync::mpsc::channel(8);
        let mut state = GlobalState::new(test_config(), tx);
        state.started_at = std::time::Instant::now() - Duration::from_millis(125_250);
        state.booted_at = std::time::UNIX_EPOCH + Duration::from_secs(4_000_000_000);
        let state = Arc::new(state);
        let before = state.started_at.elapsed().as_secs() as i64;
        let result = state
            .initialize_process_from_code("/clock.c", "int create() { return uptime(); }")
            .await
            .unwrap()
            .result();
        let after = state.started_at.elapsed().as_secs() as i64;
        let Some(LpcRef::Int(seconds)) = result else {
            panic!("expected an integer, got {result:?}");
        };
        assert!((before..=after).contains(&seconds.0), "{seconds}");
    }

    #[tokio::test]
    async fn uptime_belongs_to_the_vm_and_is_not_reset_by_loading_objects() {
        let (tx, _rx) = tokio::sync::mpsc::channel(8);
        let mut older = GlobalState::new(test_config(), tx.clone());
        older.started_at = std::time::Instant::now() - Duration::from_secs(3600);
        let older = Arc::new(older);
        let newer = Arc::new(GlobalState::new(test_config(), tx));
        for state in [older, newer] {
            for path in ["/first.c", "/second.c"] {
                let before = state.started_at.elapsed().as_secs() as i64;
                let result = state
                    .initialize_process_from_code(path, "int create() { return uptime(); }")
                    .await
                    .unwrap()
                    .result();
                let after = state.started_at.elapsed().as_secs() as i64;
                let Some(LpcRef::Int(seconds)) = result else {
                    panic!("expected an integer, got {result:?}");
                };
                assert!((before..=after).contains(&seconds.0), "{path}: {seconds}");
            }
        }
    }

    #[test]
    fn committer_thread_exits_when_global_state_drops() {
        let (finished, received) = flume::bounded(1);
        let worker = std::thread::spawn(move || {
            let (tx, _rx) = tokio::sync::mpsc::channel(8);
            let gs = Arc::new(GlobalState::new(test_config(), tx));
            let probe = gs.committer_tx.clone();
            drop(gs);
            finished.send(probe.is_disconnected()).unwrap();
        });
        assert!(
            received
                .recv_timeout(Duration::from_secs(3))
                .expect("dropping global state did not finish committer shutdown"),
            "committer channel should be closed after the committer exited"
        );
        worker.join().unwrap();
    }

    #[tokio::test]
    async fn gc_retry_counts_are_bounded_under_continuous_refusal() {
        use std::sync::atomic::{AtomicUsize, Ordering};

        for retries in [0, 2] {
            let (tx, _rx) = tokio::sync::mpsc::channel(8);
            let mut state = GlobalState::new(test_config(), tx);
            let real = state.committer_tx.clone();
            let live = start_txn(&real).await.unwrap();
            let (sender, receiver) = flume::unbounded::<CommitProtocol>();
            let requests = Arc::new(AtomicUsize::new(0));
            let observed = requests.clone();
            let limit = retries as usize + 1;
            let forwarder = std::thread::spawn(move || {
                while let Ok(message) = receiver.recv() {
                    if matches!(&message, CommitProtocol::GcPass { .. })
                        && observed.fetch_add(1, Ordering::SeqCst) >= limit
                    {
                        drop(message);
                        break;
                    }
                    let closing = matches!(&message, CommitProtocol::Close);
                    if real.send(message).is_err() || closing {
                        break;
                    }
                }
                let _ = real.send(CommitProtocol::Close);
            });
            state.committer_tx = sender;
            let refused = state
                .gc_when_quiet(retries, Duration::ZERO)
                .await
                .unwrap()
                .unwrap_err();
            assert_eq!(refused.live, 1);
            assert_eq!(requests.load(Ordering::SeqCst), limit);
            drop(live);
            drop(state);
            forwarder.join().unwrap();
        }
    }

    /// A `GlobalState` with a live committer and the in-game test config
    /// (whose code root is `tests/fixtures/code`).
    fn state_for_receiver() -> Arc<GlobalState> {
        let (tx, _rx) = tokio::sync::mpsc::channel(128);
        Arc::new(GlobalState::new(test_config(), tx))
    }

    /// A `&->foo(path)` pointer owned by `owner`.
    fn string_receiver_ptr(path: &str, owner: &Arc<Process>) -> FunctionPtr {
        FunctionPtrBuilder::default()
            .address(FunctionAddress::Dynamic(ustr("foo")))
            .owner(Arc::downgrade(owner))
            .partial_args(thin_vec![Some(LpcRef::String(Arc::new(
                path.to_string().into()
            )))])
            .build()
            .unwrap()
    }

    /// `ptr` resolved for a call with no arguments, seated in its owner.
    async fn resolve(gs: &Arc<GlobalState>, ptr: &FunctionPtr) -> Result<Option<ResolvedCall>> {
        let seat = ptr.owner.upgrade().expect("a live owner");
        resolve_pointer_call(gs, ptr, &[], seat, None, None).await
    }

    /// The receiver `ptr` resolves to.
    async fn receiver_of(gs: &Arc<GlobalState>, ptr: &FunctionPtr) -> Arc<Process> {
        resolve(gs, ptr)
            .await
            .unwrap()
            .expect("a receiver defining `foo`")
            .process
    }

    /// A `/dynamic_receiver` process defining `foo`, in no map and no cell.
    async fn receiver_process(gs: &GlobalState) -> Arc<Process> {
        compile_process_from_code(
            &gs.object_space,
            "/dynamic_receiver.c",
            "void foo() {}",
            None,
            None,
        )
        .await
        .unwrap()
        .0
    }

    /// Commit one object cell through the committer protocol, so the cell is
    /// visible to a later resolve. (A raw `Changeset::new(Version::new())`
    /// would be rejected: it is seeded at a version ahead of the committer's
    /// current one.)
    async fn commit_object_cell(gs: &GlobalState, process: Arc<Process>) -> Result<()> {
        let key = gs.object_space.path_key("/dynamic_receiver");
        let cell_id = gs.object_space.cell_id(&key);
        let mut live = start_txn(&gs.committer_tx).await?;
        let txn = TxnHandle::new(Transaction::new(live.inner.clone()));
        txn.with(|t| t.write_process(cell_id, process));
        let changeset = txn.with(|t| t.take_changeset());
        live.disarm(); // the commit carries the release
        let commit = commit_changeset(&gs.committer_tx, changeset).await?;
        let effects = txn.with(|t| t.take_effects());
        drop(live);
        commit.expect("object cell commit must succeed");
        if !effects.is_empty() {
            flush_effects(gs, effects).await;
        }
        Ok(())
    }

    /// The committed cell is the single source of truth: a receiver whose
    /// cell is already committed resolves to that exact `Arc`.
    #[tokio::test]
    async fn string_receiver_finds_committed() {
        let gs = state_for_receiver();
        let master = permissive_master(&gs.object_space).await;
        let process = receiver_process(&gs).await;
        commit_object_cell(&gs, process.clone()).await.unwrap();

        let got = receiver_of(&gs, &string_receiver_ptr("/dynamic_receiver", &master)).await;
        assert!(
            Arc::ptr_eq(&got, &process),
            "should hand back the committed process"
        );
    }

    /// An object in the physical map but with no committed cell (a bootstrap
    /// object, created outside a transaction) resolves to that same `Arc`.
    #[tokio::test]
    async fn string_receiver_finds_physical_only() {
        let gs = state_for_receiver();
        let master = permissive_master(&gs.object_space).await;
        let process = receiver_process(&gs).await;
        ObjectSpace::insert_process_physical(&gs.object_space, process.clone());

        let got = receiver_of(&gs, &string_receiver_ptr("/dynamic_receiver", &master)).await;
        assert!(
            Arc::ptr_eq(&got, &process),
            "should hand back the physical process"
        );
    }

    /// A committed cell that reads back absent while the physical object is
    /// still present (a committed, not-yet-flushed destruct) is a miss: a
    /// fresh object is created, never the destructed one handed back.
    #[tokio::test]
    async fn string_receiver_unflushed_destruct_creates_fresh() {
        let gs = state_for_receiver();
        let master = permissive_master(&gs.object_space).await;
        let process = receiver_process(&gs).await;
        let key = gs.object_space.path_key("/dynamic_receiver");
        let cell_id = gs.object_space.cell_id(&key);

        commit_object_cell(&gs, process.clone()).await.unwrap();
        ObjectSpace::insert_process_physical(&gs.object_space, process.clone());

        // Commit destruction without flushing the physical removal.
        let mut live = start_txn(&gs.committer_tx).await.unwrap();
        let txn = TxnHandle::new(Transaction::new(live.inner.clone()));
        txn.with(|t| t.remove_object(cell_id, process.clone()));
        let changeset = txn.with(|t| t.take_changeset());
        live.disarm(); // the commit carries the release
        let commit = commit_changeset(&gs.committer_tx, changeset).await.unwrap();
        drop(live);
        commit.expect("destruct commit must succeed");

        assert!(
            gs.committed_object(cell_id).is_none(),
            "cell must read back absent"
        );
        assert!(
            gs.object_space.lookup(&key).is_some(),
            "physical entry still present"
        );

        let fresh = receiver_of(&gs, &string_receiver_ptr("/dynamic_receiver", &master)).await;
        assert!(
            !Arc::ptr_eq(&fresh, &process),
            "the destructed object must not be handed out"
        );
        let committed = gs.committed_object(cell_id).expect("cell committed");
        let physical = gs.object_space.lookup(&key).expect("physically present");
        assert!(Arc::ptr_eq(&committed, &fresh));
        assert!(Arc::ptr_eq(&physical, &fresh));
    }

    /// A true miss compiles the file, initializes it in a nested task riding
    /// the same attempt, and commits the cell plus the physical insert, so
    /// the receiver is usable and already initialized when this returns.
    #[tokio::test]
    async fn string_receiver_miss_creates_transactionally() {
        let gs = state_for_receiver();
        let master = permissive_master(&gs.object_space).await;

        let got = receiver_of(&gs, &string_receiver_ptr("/dynamic_receiver", &master)).await;

        let key = gs.object_space.process_key(&got);
        assert!(
            gs.object_space.lookup(&key).is_some(),
            "created receiver must be physically present"
        );
        let cell_id = gs
            .object_space
            .get_cell_id(&key)
            .expect("cell must be minted");
        assert!(
            gs.committed_object(cell_id).is_some(),
            "created receiver's cell must be committed"
        );
        assert!(
            gs.is_initialized(&got),
            "a create-on-miss initializes the receiver in the same attempt"
        );
    }

    /// Two concurrent creates of the same unknown path both succeed and the
    /// committed cell holds the receiver: the create is serialized through the
    /// committer on a single cell for the path.
    #[tokio::test]
    async fn string_receiver_concurrent_creates_converge() {
        let gs = state_for_receiver();
        let master = permissive_master(&gs.object_space).await;

        let ptr = string_receiver_ptr("/dynamic_receiver", &master);
        let (ra, rb) = tokio::join!(resolve(&gs, &ptr), resolve(&gs, &ptr));
        let a = ra
            .unwrap()
            .expect("concurrent create A should succeed")
            .process;
        let b = rb
            .unwrap()
            .expect("concurrent create B should succeed")
            .process;

        let key = gs.object_space.process_key(&a);
        assert_eq!(
            key,
            gs.object_space.process_key(&b),
            "both must target the same path"
        );
        assert!(Arc::ptr_eq(&a, &b), "both callers must get the one object");
        let cell_id = gs.object_space.get_cell_id(&key).expect("cell must exist");
        let committed = gs
            .committed_object(cell_id)
            .expect("cell must hold a committed process");
        let physical = gs
            .object_space
            .lookup(&key)
            .expect("receiver must be physically present");
        assert!(Arc::ptr_eq(&committed, &a));
        assert!(Arc::ptr_eq(&physical, &a));
    }

    /// A rejected create re-runs: the second round finds the committed cell
    /// or creates again, and the one object it returns is the committed and
    /// physical one.
    #[tokio::test]
    async fn string_receiver_create_survives_a_rejected_commit() {
        let (tx, _rx) = tokio::sync::mpsc::channel(128);
        let gs = Arc::new(GlobalState::new_rejecting(Arc::new(test_config()), tx, 1));
        let master = permissive_master(&gs.object_space).await;

        let got = receiver_of(&gs, &string_receiver_ptr("/dynamic_receiver", &master)).await;

        let key = gs.object_space.process_key(&got);
        let cell_id = gs.object_space.get_cell_id(&key).expect("cell must exist");
        let committed = gs.committed_object(cell_id).expect("cell committed");
        let physical = gs.object_space.lookup(&key).expect("physically present");
        assert!(Arc::ptr_eq(&committed, &got));
        assert!(Arc::ptr_eq(&physical, &got));
        assert_eq!(
            gs.committer_stats().await.unwrap().commits,
            1,
            "one round was rejected synthetically, the next committed"
        );
    }

    /// A find hit has nothing to commit: the second resolve of a path adds
    /// no commit.
    #[tokio::test]
    async fn string_receiver_find_hit_commits_nothing() {
        let gs = state_for_receiver();
        let master = permissive_master(&gs.object_space).await;
        let ptr = string_receiver_ptr("/dynamic_receiver", &master);

        let created = receiver_of(&gs, &ptr).await;
        assert_eq!(gs.committer_stats().await.unwrap().commits, 1);

        let found = receiver_of(&gs, &ptr).await;
        assert!(Arc::ptr_eq(&created, &found));
        assert_eq!(gs.committer_stats().await.unwrap().commits, 1);
    }

    /// A receiver that is not a path resolves in place and commits nothing:
    /// an efun pointer runs in its owner, an object receiver is looked up
    /// as it is, and `&->foo()` with no receiver at all is an error.
    #[tokio::test]
    async fn a_non_path_receiver_commits_nothing() {
        let gs = state_for_receiver();
        let master = permissive_master(&gs.object_space).await;
        let before = gs.committer_stats().await.unwrap().commits;

        let efun = FunctionPtrBuilder::default()
            .owner(Arc::downgrade(&master))
            .address(FunctionAddress::Efun(ustr("find_object")))
            .build()
            .unwrap();
        let resolved = resolve(&gs, &efun)
            .await
            .unwrap()
            .expect("an efun resolves");
        assert!(Arc::ptr_eq(&resolved.process, &master));

        let obj_arg = FunctionPtrBuilder::default()
            .owner(Arc::downgrade(&master))
            .address(FunctionAddress::Dynamic(ustr("foo")))
            .partial_args(thin_vec![Some(LpcRef::Object(Arc::downgrade(&master)))])
            .build()
            .unwrap();
        assert!(
            resolve(&gs, &obj_arg).await.unwrap().is_none(),
            "the master defines no `foo`"
        );

        let no_args = FunctionPtrBuilder::default()
            .owner(Arc::downgrade(&master))
            .address(FunctionAddress::Dynamic(ustr("foo")))
            .build()
            .unwrap();
        let err = resolve(&gs, &no_args)
            .await
            .unwrap_err()
            .diagnostic_string();
        assert!(
            err.contains("needs an object or path as its receiver"),
            "{err}"
        );

        assert_eq!(gs.committer_stats().await.unwrap().commits, before);
    }

    /// A rejected parent attempt that lazily initialized a callee re-runs
    /// and initializes it again, rather than leaving its globals null.
    #[tokio::test]
    async fn lazy_callee_init_survives_a_rejected_commit() {
        let (tx, _rx) = tokio::sync::mpsc::channel(128);
        let gs = Arc::new(GlobalState::new_rejecting(Arc::new(test_config()), tx, 1));

        let (target, _) = compile_process_from_code(
            &gs.object_space,
            "/target.c",
            "int i = 123; int get() { return i; }",
            None,
            None,
        )
        .await
        .unwrap();
        ObjectSpace::insert_process_physical(&gs.object_space, target.clone());
        assert!(!gs.is_initialized(&target));

        let (caller, _) = compile_process_from_code(
            &gs.object_space,
            "/caller.c",
            r#"int r = "/target"->get();"#,
            None,
            None,
        )
        .await
        .unwrap();
        process_insert_and_initialize_program::<MAX_CALL_STACK_SIZE>(
            caller.clone(),
            TaskTemplate::from(gs.clone()),
        )
        .await
        .unwrap();

        assert_eq!(gs.committed_global(&target, 0), LpcRef::from(123));
        assert_eq!(gs.committed_global(&caller, 0), LpcRef::from(123));
        assert!(gs.is_initialized(&target));
        assert_eq!(gs.committer_stats().await.unwrap().commits, 1);
    }

    /// Two attempts claiming one initialization conflict at commit; the
    /// loser then finds the object initialized.
    #[tokio::test]
    async fn concurrent_init_claims_conflict_at_commit() {
        let (tx, _rx) = tokio::sync::mpsc::channel(8);
        let gs = Arc::new(GlobalState::new(test_config(), tx));
        let process = Arc::new(Process::default());

        let mut a = start_txn(&gs.committer_tx).await.unwrap();
        let mut b = start_txn(&gs.committer_tx).await.unwrap();
        let txn_a = TxnHandle::new(Transaction::new(a.inner.clone()));
        let txn_b = TxnHandle::new(Transaction::new(b.inner.clone()));
        assert!(process.claim_init(&txn_a));
        assert!(process.claim_init(&txn_b));
        assert!(
            !process.claim_init(&txn_a),
            "a second claim in one attempt is a no-op"
        );

        let changeset_a = txn_a.with(|t| t.take_changeset());
        let changeset_b = txn_b.with(|t| t.take_changeset());
        // the commits carry the releases
        a.disarm();
        b.disarm();
        assert!(
            commit_changeset(&gs.committer_tx, changeset_a)
                .await
                .unwrap()
                .is_ok()
        );
        assert!(
            commit_changeset(&gs.committer_tx, changeset_b)
                .await
                .unwrap()
                .is_err()
        );
        drop(a);
        drop(b);

        assert!(gs.is_initialized(&process));
        let c = start_txn(&gs.committer_tx).await.unwrap();
        let txn_c = TxnHandle::new(Transaction::new(c.inner.clone()));
        assert!(process.is_initialized(&txn_c));
        assert!(!process.claim_init(&txn_c));
    }

    #[test]
    fn queue_length_reports_messages_waiting_for_the_committer() {
        let (tx, _rx) = tokio::sync::mpsc::channel(8);
        let mut state = GlobalState::new(test_config(), tx);
        let real = state.committer_tx.clone();
        let (sender, receiver) = flume::unbounded::<CommitProtocol>();
        let (release, held) = flume::bounded::<()>(1);
        let forwarder = std::thread::spawn(move || {
            let _ = held.recv();
            while let Ok(message) = receiver.recv() {
                let closing = matches!(&message, CommitProtocol::Close);
                if real.send(message).is_err() || closing {
                    break;
                }
            }
            let _ = real.send(CommitProtocol::Close);
        });
        state.committer_tx = sender;
        let empty = state.committer_queue_len();
        let mut replies = Vec::new();
        for _ in 0..3 {
            let (reply, received) = flume::bounded(1);
            state
                .committer_tx
                .send(CommitProtocol::Stats { reply })
                .unwrap();
            replies.push(received);
        }
        let queued = state.committer_queue_len();
        release.send(()).unwrap();
        assert_eq!(empty, 0);
        assert_eq!(queued, 3);
        drop(state);
        forwarder.join().unwrap();
    }

    #[tokio::test]
    async fn local_callbacks_use_the_live_receiver_and_initialize_it() {
        let gs = state_for_receiver();
        let _master = permissive_master(&gs.object_space).await;
        let (receiver, _) = compile_process_from_code(
            &gs.object_space,
            "/local_callback.c",
            "int marker = 7; void foo() { marker = 9; }",
            None,
            None,
        )
        .await
        .unwrap();
        ObjectSpace::insert_process_physical(&gs.object_space, receiver.clone());
        let function = receiver
            .initial_program()
            .lookup_function("foo")
            .unwrap()
            .clone();
        let dead_owner = Arc::new(Process::default());
        let owner = Arc::downgrade(&dead_owner);
        drop(dead_owner);
        let pointer = FunctionPtrBuilder::default()
            .owner(owner)
            .address(FunctionAddress::local(
                &receiver,
                function,
                &TxnHandle::empty(),
            ))
            .build()
            .unwrap();
        assert!(!gs.is_initialized(&receiver));
        let prepared = gs
            .prepare_function_ptr(&pointer, &[], None)
            .await
            .unwrap()
            .unwrap();
        assert!(gs.is_initialized(&receiver));
        assert_eq!(gs.committed_global(&receiver, 0), LpcRef::from(7));
        prepared.execute(1000).await.unwrap();
        assert_eq!(gs.committed_global(&receiver, 0), LpcRef::from(9));
    }

    async fn publish_callback_code(gs: &Arc<GlobalState>, receiver: &Arc<Process>, code: &str) {
        use crate::interpreter::process::ProgramImage;

        let path = receiver.initial_program().filename.as_ref().clone();
        let (replacement, _) = compile_process_from_code(&gs.object_space, path, code, None, None)
            .await
            .unwrap();
        assert_eq!(replacement.initial_program().num_globals, 1);
        let mut live = start_txn(&gs.committer_tx).await.unwrap();
        let txn = TxnHandle::new(Transaction::new(live.inner.clone()));
        let old = receiver.image(&txn);
        let image = Arc::new(ProgramImage::migrate(
            replacement.initial_program().clone(),
            &old,
            &[(0, 0)],
        ));
        txn.with(|t| t.write_image(receiver, image));
        live.disarm();
        commit_changeset(&gs.committer_tx, txn.with(Transaction::take_changeset))
            .await
            .unwrap()
            .unwrap();
    }

    #[tokio::test]
    async fn prepared_named_callbacks_resolve_committed_code_updates() {
        use lpc_rs_utils::config::ConfigBuilder;

        for kind in ["dynamic", "call_other", "simul"] {
            let config = crate::test_config_builder!()
                .simul_efun_file("/callback_simul.c")
                .build()
                .unwrap();
            let (tx, _rx) = tokio::sync::mpsc::channel(8);
            let gs = Arc::new(GlobalState::new(config, tx));
            let owner = permissive_master(&gs.object_space).await;
            let path = if kind == "simul" {
                "/callback_simul.c"
            } else {
                "/callback.c"
            };
            let receiver = gs
                .initialize_process_from_code(path, "int marker; void foo() { marker = 11; }")
                .await
                .unwrap()
                .context
                .process;
            let object = LpcRef::Object(Arc::downgrade(&receiver));
            let (address, partial_args) = match kind {
                "dynamic" => (
                    FunctionAddress::Dynamic(ustr("foo")),
                    thin_vec![Some(object)],
                ),
                "call_other" => (
                    FunctionAddress::Efun(ustr("call_other")),
                    thin_vec![Some(object), Some(LpcRef::from("foo"))],
                ),
                "simul" => (FunctionAddress::SimulEfun(ustr("foo")), thin_vec![]),
                _ => unreachable!(),
            };
            let pointer = FunctionPtrBuilder::default()
                .owner(Arc::downgrade(&owner))
                .address(address)
                .partial_args(partial_args)
                .build()
                .unwrap();
            let prepared = gs
                .prepare_function_ptr(&pointer, &[], None)
                .await
                .unwrap()
                .unwrap();
            publish_callback_code(&gs, &receiver, "int marker; void foo() { marker = 22; }").await;
            prepared.execute(1000).await.unwrap();
            assert_eq!(
                gs.committed_global(&receiver, 0),
                LpcRef::from(22),
                "{kind}"
            );
        }
    }

    #[tokio::test]
    async fn ordinary_efun_callbacks_execute_the_builtin_in_the_owner() {
        let gs = state_for_receiver();
        let _master = permissive_master(&gs.object_space).await;
        let owner = gs
            .initialize_process_from_code("/efun_owner.c", "void create() {}")
            .await
            .unwrap()
            .context
            .process;
        let pointer = FunctionPtrBuilder::default()
            .owner(Arc::downgrade(&owner))
            .address(FunctionAddress::Efun(ustr("enable_commands")))
            .build()
            .unwrap();
        let prepared = gs
            .prepare_function_ptr(&pointer, &[], None)
            .await
            .unwrap()
            .unwrap();
        prepared.execute(1000).await.unwrap();
        let live = start_txn(&gs.committer_tx).await.unwrap();
        let txn = TxnHandle::new(Transaction::new(live.inner.clone()));
        assert!(owner.commands_enabled(&txn));
    }
}
