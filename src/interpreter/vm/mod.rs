use std::{sync::Arc, time::Duration};

use lpc_rs_core::lpc_path::LpcPath;
use lpc_rs_errors::{Result, lpc_error};
use lpc_rs_utils::config::Config;
use tokio::{signal, sync::mpsc::Receiver};
use tracing::{debug, error, info, instrument, warn};
use vm_op::VmOp;

use crate::{
    compile_time_config::VM_CHANNEL_CAPACITY,
    interpreter::{
        SHUTDOWN,
        task::{apply_function::apply_function_in_master, task_template::TaskTemplate},
        task_context::TaskContext,
        vm::global_state::GlobalState,
    },
    telnet::{Telnet, ops::ConnectionOp},
};

/// How long shutdown waits for the last connection loop to flush and exit.
const SHUTDOWN_DRAIN: Duration = Duration::from_secs(2);

mod clean_up;
pub(crate) mod gc_requests;
mod initiate_login;
mod object_initializers;
mod preload;
mod prioritize_call_out;
pub(crate) mod regex_cache;

pub mod binding;
pub mod global_state;
pub mod object_recompile;
pub mod object_update;
pub(crate) mod system_recompile;
pub mod vm_op;

#[derive(Debug)]
#[readonly::make]
pub struct Vm {
    pub global_state: Arc<GlobalState>,

    /// The listener; one loop per accepted connection.
    telnet: Telnet,

    sockets: Option<crate::interpreter::sockets::SocketRuntime>,

    /// The channel used to receive [`VmOp`]s from other locations
    rx: Receiver<VmOp>,
}

impl Vm {
    /// Create a new [`Vm`].
    pub fn new<C>(config: C) -> Self
    where
        C: Into<Arc<Config>>,
    {
        let (tx, rx) = tokio::sync::mpsc::channel(VM_CHANNEL_CAPACITY);

        Self {
            global_state: Arc::new(GlobalState::new(config, tx)),
            telnet: Telnet::new(),
            sockets: None,
            rx,
        }
    }

    /// The next op waiting for the main loop, if any.
    #[cfg(test)]
    pub(crate) fn next_op(&mut self) -> Option<VmOp> {
        self.rx.try_recv().ok()
    }

    /// The main initialization method for the VM.
    ///
    /// This method will load the master object and simul_efun file, add
    /// the master object to the object space, run the master's boot applies
    /// (`epilog`, then `preload` per listed file), start networking, and
    /// then start the main loop.
    pub async fn boot(&mut self) -> lpc_rs_errors::Result<i32> {
        self.bootstrap().await?;
        self.start_sockets()?;
        self.preload().await;

        let config = &self.global_state.config;
        let address = format!("{}:{}", config.bind_address, config.port);
        self.telnet
            .run(address, TaskTemplate::from(self.global_state.clone()))
            .await?;
        self.run().await
    }

    /// Load and initialize the master object and simul_efuns.
    ///
    /// # Returns
    /// * `Ok(TaskContext)` - The [`TaskContext`] for the master object
    /// * `Err(LpcError)` - If there was an error.
    pub async fn bootstrap(&mut self) -> Result<TaskContext> {
        if let Some(Err(e)) = self.global_state.initialize_simul_efuns().await {
            e.emit_diagnostics();
            return Err(e);
        }

        let config = &self.global_state.config;
        let master_path = LpcPath::new_in_game(&*config.master_object, "/", &*config.lib_dir);
        self.global_state
            .initialize_process_from_path(&master_path)
            .await
            .map(|t| t.context)
    }

    /// Run the [`Vm`]'s main loop, which is the main event loop for the entire system.
    /// Assumes `bootstrap()` has already been called.
    /// This runs on the main execution thread, and should never do any work itself.
    /// Spawn a task to do anything beyond message handling, or logging.
    /// Returns the process exit code: `shutdown(code)`'s, 0 on a signal.
    #[instrument(skip_all)]
    pub async fn run(&mut self) -> lpc_rs_errors::Result<i32> {
        self.start_sockets()?;
        let mut exit_code = 0;
        let gc_interval = self.global_state.config.gc_interval;
        // `interval` panics on a zero period; a disabled collector is gated off at the arm.
        let mut gc_tasks = tokio::task::JoinSet::new();
        let mut gc_ticks = tokio::time::interval(Duration::from_secs(gc_interval.max(1)));
        gc_ticks.tick().await;
        let clean_up_interval = self.global_state.config.clean_up_interval;
        let mut cleanup_ticks =
            tokio::time::interval(Duration::from_secs(clean_up_interval.clamp(1, 60)));
        cleanup_ticks.set_missed_tick_behavior(tokio::time::MissedTickBehavior::Skip);
        cleanup_ticks.tick().await;
        let mut cleanup_tasks = tokio::task::JoinSet::new();
        let cache_idle = self.global_state.config.compiler_cache_idle_time;
        let mut cache_ticks = tokio::time::interval(Duration::from_secs(cache_idle.clamp(1, 30)));
        cache_ticks.set_missed_tick_behavior(tokio::time::MissedTickBehavior::Skip);
        cache_ticks.tick().await;
        let mut cache_tasks = tokio::task::JoinSet::new();

        // Process managers stop a server with TERM first; it must reach the
        // same clean shutdown as Ctrl-C.
        let mut sigterm = signal::unix::signal(signal::unix::SignalKind::terminate())
            .map_err(|e| lpc_error!("installing the SIGTERM handler: {e}"))?;

        loop {
            tokio::select! {
                biased; // we want signal handlers checked first, always.
                _ = signal::ctrl_c() => {
                    // SIGINT on Linux
                    info!("Ctrl-C received... shutting down");
                    break;
                }
                _ = sigterm.recv() => {
                    info!("SIGTERM received... shutting down");
                    break;
                }
                Some(result) = gc_tasks.join_next(), if !gc_tasks.is_empty() => {
                    if let Err(error) = result {
                        self.global_state.gc_requests.finish(gc_requests::Status::Failed);
                        error!("GC task failed: {error}");
                    }
                }
                _ = self.global_state.gc_requests.ready.notified(), if gc_tasks.is_empty() => {
                    let state = self.global_state.clone();
                    if state.gc_requests.start_batch() {
                        gc_tasks.spawn(async move { state.run_requested_gc().await; });
                    }
                }
                _ = gc_ticks.tick(), if gc_interval > 0 && gc_tasks.is_empty() => {
                    let global_state = self.global_state.clone();
                    gc_tasks.spawn(async move {
                        match global_state.gc_when_quiet(20, Duration::from_millis(100)).await {
                            Ok(Ok(_)) => {},
                            Ok(Err(refused)) => debug!("gc pass skipped this period: {refused}"),
                            Err(e) => error!("gc pass failed: {e}"),
                        }
                    });
                }
                Some(result) = cleanup_tasks.join_next(), if !cleanup_tasks.is_empty() => {
                    if let Err(error) = result {
                        error!("cleanup sweep failed: {error}");
                    }
                }
                Some(result) = cache_tasks.join_next(), if !cache_tasks.is_empty() => {
                    match result {
                        Ok(released) if released > 0 => debug!(released, "expired compiler-cache entries"),
                        Err(error) => error!("compiler-cache expiration failed: {error}"),
                        _ => {}
                    }
                }
                _ = cache_ticks.tick(), if cache_idle > 0 => {
                    if cache_tasks.is_empty() {
                        let space = self.global_state.object_space.clone();
                        cache_tasks.spawn_blocking(move || space.expire_compiler_caches());
                    }
                }
                _ = cleanup_ticks.tick(), if clean_up_interval > 0 => {
                    if cleanup_tasks.is_empty() {
                        let state = self.global_state.clone();
                        cleanup_tasks.spawn(async move { state.clean_up().await; });
                    }
                }
                Some(op) = self.rx.recv() => {
                    match op {
                        VmOp::InitiateLogin(connection) => {
                            self.initiate_login(connection).await;
                        }
                        VmOp::PrioritizeCallOut(id) => {
                            self.global_state.prioritize_call_out(id).await;
                        }
                        VmOp::ObjectUpdate(request) => {
                            let state = self.global_state.clone();
                            tokio::spawn(async move { state.run_object_update(request).await; });
                        }
                        VmOp::Shutdown(code) => {
                            info!("shutdown({code}) committed... shutting down");
                            exit_code = code;
                            break;
                        }
                    }
                }
            }
        }

        // Only the VM shuts down on its own. Everything else shuts down only at the behest of the VM.
        gc_tasks.shutdown().await;
        cleanup_tasks.shutdown().await;
        while cache_tasks.join_next().await.is_some() {}
        self.shutdown().await?;
        Ok(exit_code)
    }

    /// Shut down the [`Vm`], and all subsystems: stop accepting, tell every
    /// connection, stop raw TCP, run the master's `shutdown()`, unbind and close every
    /// connection while the committer is still open, then wait for the
    /// loops to finish flushing.
    pub async fn shutdown(&mut self) -> Result<()> {
        self.telnet.shutdown();
        let global_state = self.global_state.clone();
        for connection in global_state.registry.connections() {
            let _ = connection.send(ConnectionOp::Shutdown);
        }
        global_state.with_call_outs_mut(|c| c.clear());

        if let Some(sockets) = self.sockets.take() {
            sockets.shutdown().await?;
        }

        match apply_function_in_master(
            SHUTDOWN,
            &[],
            TaskTemplate::from(global_state.clone()),
            Some(5000), // a much longer timeout than normal, to allow for saving.
        )
        .await
        {
            Some(Ok(_)) => {
                debug!("shutdown() successfully applied in master object");
            }
            Some(Err(e)) => {
                error!("shutdown() in master object errored: {}", e);
            }
            None => {
                debug!("shutdown() not defined in the master object, so nothing to do");
            }
        }

        for connection in global_state.registry.connections() {
            global_state.detach(&connection, None).await;
        }

        // Stop the STM committer deterministically as the VM winds down,
        // after the master's shutdown hook has run. GlobalState's Drop will also
        // close + join; this just makes the ordering explicit.
        global_state.close_committer();

        let drained = tokio::time::timeout(SHUTDOWN_DRAIN, async {
            while !global_state.registry.is_empty() {
                tokio::time::sleep(Duration::from_millis(10)).await;
            }
        })
        .await;
        if drained.is_err() {
            warn!(
                "{} connections still open after {:?}",
                global_state.registry.len(),
                SHUTDOWN_DRAIN
            );
        }

        Ok(())
    }

    /// Start TCP callbacks and IO once; boot and run call this automatically.
    /// Embedded users may call this after installing their master policy.
    pub fn start_sockets(&mut self) -> Result<()> {
        if self.sockets.is_none() {
            self.sockets = Some(crate::interpreter::sockets::SocketRuntime::start(
                &self.global_state,
            )?);
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    #[tokio::test(start_paused = true)]
    async fn shutdown_with_no_connections_does_not_wait_for_a_drain() {
        let mut vm = super::Vm::new(crate::test_support::test_config());
        let started = tokio::time::Instant::now();

        vm.shutdown().await.unwrap();

        assert_eq!(started.elapsed(), std::time::Duration::ZERO);
    }

    #[tokio::test]
    async fn boot_preloads_before_returning_a_listener_error() {
        use crate::test_support::{PERMISSIVE_MASTER, lib_holding, string_global};
        use lpc_rs_utils::config::ConfigBuilder;
        let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let port = listener.local_addr().unwrap().port();
        let source = format!(
            r#"{PERMISSIVE_MASTER}
            string loaded = "";
            string *epilog(int load_empty) {{ return ({{ "/preloaded" }}); }}
            void preload(string file) {{ loaded += file; }}
        "#
        );
        let root = lib_holding("boot-listener-error", &[("secure/master.c", &source)]);
        let config = ConfigBuilder::default()
            .lib_dir(root.to_str().unwrap())
            .bind_address("127.0.0.1")
            .port(port)
            .build()
            .unwrap();
        let mut vm = super::Vm::new(config);
        let error = vm
            .boot()
            .await
            .expect_err("the occupied listener must reject boot");
        assert!(
            error.to_string().contains("telnet failed to bind"),
            "{error}"
        );
        let master = vm.global_state.object_space.master_object().unwrap();
        assert_eq!(string_global(&vm, &master, "loaded"), "/preloaded");
        vm.shutdown().await.unwrap();
        drop(listener);
    }

    #[tokio::test]
    async fn idle_compiler_caches_expire_without_gc_cleanup_or_further_compilation() {
        let config = lpc_rs_utils::config::ConfigBuilder::default()
            .compiler_cache_idle_time(1)
            .gc_interval(0u64)
            .clean_up_interval(0u64)
            .build()
            .unwrap();
        let mut vm = super::Vm::new(config);
        let context = vm
            .initialize_process_from_code(
                "/secure/master.c",
                "#define VALUE 123\nint value() { return VALUE; }",
            )
            .await
            .unwrap();
        let process = context.context.process;
        let state = vm.global_state.clone();
        let before = state.object_space.compiler_cache_stats();
        assert!(before.parser.entries > 0 && before.definitions.entries > 0);
        let program = process.initial_program().clone();
        let objects = state.object_space.len();
        let (result, ()) = tokio::join!(vm.run(), async {
            tokio::time::timeout(std::time::Duration::from_secs(10), async {
                loop {
                    let stats = state.object_space.compiler_cache_stats();
                    if stats.parser.entries == 0 && stats.definitions.entries == 0 {
                        assert_eq!(stats.parser.estimated_bytes, 0);
                        assert_eq!(stats.definitions.estimated_bytes, 0);
                        break;
                    }
                    tokio::time::sleep(std::time::Duration::from_millis(10)).await;
                }
            })
            .await
            .unwrap();
            assert_eq!(state.object_space.len(), objects);
            assert!(std::sync::Arc::ptr_eq(process.initial_program(), &program));
            state.tx.send(super::VmOp::Shutdown(0)).await.unwrap();
        });
        assert_eq!(result.unwrap(), 0);
    }

    use indoc::indoc;

    use super::*;
    use crate::{
        interpreter::{
            CommittedReader,
            lpc_ref::LpcRef,
            process::Process,
            stm::{GcRefused, start_txn},
            task::apply_function::apply_function_by_name,
        },
        test_support::{TempLib, permissive_master, temp_lib_config, test_config},
    };

    /// Closures held only by another object's committed global keep their
    /// captured cells across a pass; the cells go once nothing holds them.
    #[tokio::test]
    async fn test_gc() {
        let vm = Vm::new(test_config());
        let storage = indoc! { r#"
            function *storage = ({});
            int total;

            void store(function f) {
                storage += ({ f });
            }

            void runem() {
                foreach (f: storage) {
                    total += f();
                }
            }
        "# };

        let runner = indoc! { r#"
            void create() {
                int i = -1;

                object storage = clone_object("/storage");

                while(++i < 5) {
                    storage->store((: i :));
                }
            }
        "# };

        let ctx1 = vm.initialize_string(storage, "storage").await.unwrap();
        let _ctx2 = vm.initialize_string(runner, "runner").await.unwrap();
        let storage_proc = vm.global_state.object_space.lookup("/storage#0").unwrap();
        let template = TaskTemplate::from(ctx1.global_state.clone());

        // The only garbage is the arrays `+=` left behind; the capture cell stays.
        vm.global_state.gc().await.unwrap().unwrap();

        apply_function_by_name("runem", &[], storage_proc.clone(), template.clone(), None)
            .await
            .unwrap()
            .unwrap();
        // Five closures over one cell, which the loop left at 5.
        assert_eq!(
            vm.global_state.committed_global(&storage_proc, 1),
            LpcRef::from(25)
        );

        vm.global_state.object_space.clear();

        let report = vm.global_state.gc().await.unwrap().unwrap();
        assert!(
            report.reclaimed > 0,
            "unreachable objects' cells are reclaimed"
        );
    }

    #[tokio::test]
    async fn gc_preserves_values_captured_only_by_command_rules() {
        use crate::interpreter::stm::{Transaction, start_txn};

        let vm = Vm::new(test_config());
        let actor = vm
            .initialize_process_from_code(
                "/rule_capture.c",
                r#"
            void create() {
                enable_commands();
                set_this_player(this_object());
                int *values = ({ 42 });
                add_action((: values[0] :), "look");
                add_rule("'peek'", (: values[0] :));
            }
            void clear() { disable_commands(); }
        "#,
            )
            .await
            .unwrap()
            .context
            .process;
        let captures: std::collections::HashSet<_> = vm
            .global_state
            .committed_rules(&actor)
            .iter()
            .flat_map(|rule| rule.pointer().unwrap().upvalue_ptrs.iter().copied())
            .collect();
        assert!(!captures.is_empty());
        vm.global_state.gc().await.unwrap().unwrap();
        {
            let live = start_txn(&vm.global_state.committer_tx).await.unwrap();
            let mut txn = Transaction::new(live.inner.clone());
            for cell in &captures {
                let Some(LpcRef::Array(array)) = txn.read(*cell) else {
                    panic!("the rule's captured array was reclaimed");
                };
                assert_eq!(
                    txn.read_array(array.id).unwrap().array,
                    vec![LpcRef::from(42)]
                );
            }
        }
        apply_function_by_name(
            "clear",
            &[],
            actor,
            TaskTemplate::from(vm.global_state.clone()),
            None,
        )
        .await
        .unwrap()
        .unwrap();
        vm.global_state.gc().await.unwrap().unwrap();
        let live = start_txn(&vm.global_state.committer_tx).await.unwrap();
        let mut txn = Transaction::new(live.inner.clone());
        assert!(captures.iter().all(|cell| txn.read(*cell).is_none()));
    }

    /// The cell of a closure that died with its frame is reclaimed.
    #[tokio::test]
    async fn gc_reclaims_the_cells_of_a_popped_frame() {
        let vm = Vm::new(test_config());
        let code = indoc! { r#"
            void create() { int j = 1; function f = (: j :); }
        "# };
        vm.initialize_string(code, "popped").await.unwrap();

        let report = vm.global_state.gc().await.unwrap().unwrap();
        assert_eq!(report.reclaimed, 1);
    }

    /// A destructed object's committed globals are reclaimed.
    #[tokio::test]
    async fn gc_reclaims_a_destructed_objects_globals() {
        let vm = Vm::new(test_config());
        permissive_master(&vm.global_state.object_space).await;
        let code = indoc! { r#"
            void create() {
                object o = clone_object("/ptr_target");
                destruct(o);
            }
        "# };
        vm.initialize_string(code, "destructor").await.unwrap();

        let report = vm.global_state.gc().await.unwrap().unwrap();
        assert!(report.reclaimed >= 1, "{report:?}");
    }

    mod gc_when_quiet {
        use std::time::Duration;

        use super::*;

        #[tokio::test]
        async fn runs_at_once_when_nothing_is_in_flight() {
            let vm = Vm::new(test_config());
            vm.global_state
                .gc_when_quiet(3, Duration::from_millis(10))
                .await
                .unwrap()
                .unwrap();
        }

        #[tokio::test]
        async fn waits_for_a_transaction_to_finish() {
            let vm = Vm::new(test_config());
            let tx = vm.global_state.committer_tx.clone();
            let live = start_txn(&tx).await.unwrap();

            let releaser = tokio::spawn(async move {
                tokio::time::sleep(Duration::from_millis(50)).await;
                drop(live);
            });
            vm.global_state
                .gc_when_quiet(20, Duration::from_millis(10))
                .await
                .unwrap()
                .unwrap();
            releaser.await.unwrap();
        }

        #[tokio::test]
        async fn gives_up_after_its_retries() {
            let vm = Vm::new(test_config());
            let tx = vm.global_state.committer_tx.clone();
            let _live = start_txn(&tx).await.unwrap();

            let refused = vm
                .global_state
                .gc_when_quiet(3, Duration::from_millis(5))
                .await
                .unwrap()
                .unwrap_err();
            assert_eq!(refused, GcRefused { live: 1 });
        }

        #[tokio::test]
        async fn a_dead_committer_is_not_retried() {
            let vm = Vm::new(test_config());
            vm.global_state.close_committer();
            // A request queued before the committer thread exits is never answered.
            while !vm.global_state.committer_tx.is_disconnected() {
                tokio::task::yield_now().await;
            }

            let started = std::time::Instant::now();
            let result = vm
                .global_state
                .gc_when_quiet(3, Duration::from_millis(500))
                .await;

            assert!(result.is_err(), "{result:?}");
            assert!(started.elapsed() < Duration::from_millis(500));
        }
    }

    /// A GC pass is refused while a transaction is in flight. The transaction
    /// is pinned by holding a [`crate::interpreter::stm::LiveSnapshot`] across
    /// the `gc` call.
    #[tokio::test]
    async fn gc_refuses_while_transaction_in_flight() {
        let vm = Vm::new(test_config());
        let tx = vm.global_state.committer_tx.clone();

        // Baseline: nothing in flight, so a sweep goes through.
        vm.global_state.gc().await.unwrap().unwrap();

        // Pin a transaction so the committer is not quiescent.
        let live = start_txn(&tx).await.unwrap();

        let refused = vm.global_state.gc().await.unwrap().unwrap_err();
        assert_eq!(refused, GcRefused { live: 1 });

        drop(live);

        vm.global_state.gc().await.unwrap().unwrap();
    }

    /// A committed array still reachable from a live global survives the world
    /// sweep; one whose last live reference was dropped is reclaimed.
    #[tokio::test]
    async fn gc_reclaims_unreachable_committed_payload() {
        let vm = Vm::new(test_config());
        let code = indoc! { r##"
            mixed payload_a;
            mixed payload_b;

            void set_payloads() {
                payload_a = ({ 1, 2 });
                payload_b = ({ 3, 4 });
            }

            void drop_payload_a() {
                payload_a = 0;
            }
        "## };

        let ctx = vm.initialize_string(code, "gc_payload.c").await.unwrap();
        let proc = ctx.process;
        let template = TaskTemplate::from(ctx.global_state.clone());

        // Seed two live arrays into the world through a committed call. The
        // slot vars hold `LpcRef::Array` whose `SVar.id` is the payload cell.
        apply_function_by_name("set_payloads", &[], proc.clone(), template.clone(), None)
            .await
            .unwrap()
            .unwrap();

        // Extract each array's committed payload cell id from its slot.
        let cell_id = |proc: &Process| match vm.global_state.committed_global(proc, 0) {
            LpcRef::Array(svar) => svar.id,
            other => panic!("expected an array in slot 0, got {other:?}"),
        };
        let cell_a = cell_id(&proc);
        let cell_b = match vm.global_state.committed_global(&proc, 1) {
            LpcRef::Array(svar) => svar.id,
            other => panic!("expected an array in slot 1, got {other:?}"),
        };

        // Both cells live before any pass.
        assert!(vm.global_state.committed_array(cell_a).is_some());
        assert!(vm.global_state.committed_array(cell_b).is_some());

        // Reachable arrays survive the world sweep.
        vm.global_state.gc().await.unwrap().unwrap();
        assert!(
            vm.global_state.committed_array(cell_b).is_some(),
            "a payload still reachable from a live global must survive gc"
        );
        assert!(vm.global_state.committed_array(cell_a).is_some());

        // Orphan the first array: its last live reference is gone.
        apply_function_by_name("drop_payload_a", &[], proc.clone(), template.clone(), None)
            .await
            .unwrap()
            .unwrap();

        vm.global_state.gc().await.unwrap().unwrap();

        // The orphaned payload's cell is gone; the live one is not.
        assert!(
            vm.global_state.committed_array(cell_a).is_none(),
            "an orphaned committed array must be reclaimed by gc"
        );
        assert!(
            vm.global_state.committed_array(cell_b).is_some(),
            "a still-reachable committed array must survive gc"
        );
    }

    /// One transaction creates and destructs a prototype repeatedly, and
    /// returns the handles it produced. The destructed ones must not
    /// resurrect from the physical map or the committed world (the removal is
    /// deferred to commit, so both still hold the old process until then):
    /// each re-create is a fresh object, only the last survives the commit,
    /// and it is the one the physical map and the committed world agree on.
    #[tokio::test]
    async fn test_create_destruct_cycles_one_transaction() {
        let vm = Vm::new(test_config());
        permissive_master(&vm.global_state.object_space).await;

        let code = indoc! { r##"
            mixed *create() {
                object a = load_object("/example2");
                destruct(a);
                object b = load_object("/example2");
                destruct(b);
                object c = load_object("/example2");
                destruct(c);
                object d = load_object("/example2");
                return ({ a, b, c, d });
            }
        "## };

        let ctx = vm
            .initialize_string(code, "driver.c")
            .await
            .inspect_err(|e| e.emit_diagnostics())
            .expect("driver init failed");

        let LpcRef::Array(cell) = ctx.result().expect("create() must return the array") else {
            panic!("expected a 4-element array, got {:?}", ctx.result());
        };
        let arr = ctx
            .global_state
            .committed_array(cell.id)
            .expect("array payload committed");
        assert_eq!(arr.len(), 4, "array must hold the four handles");

        let handle = |i: usize| -> std::sync::Weak<Process> {
            let LpcRef::Object(h) = &arr[i] else {
                panic!("element {i} is not an object");
            };
            h.clone()
        };

        let physical = ctx
            .global_state
            .object_space
            .lookup("/example2")
            .expect("committed world must hold the surviving prototype");

        // The three destructed prototypes are gone for good: their only
        // strong roots were the cell (dropped) and the physical map
        // (RemoveObject flushed at commit).
        for i in 0..3 {
            assert!(
                handle(i).upgrade().is_none(),
                "handle {i} (a destructed prototype) must be dead after the commit"
            );
        }

        // The last re-created prototype is alive and is exactly the one the
        // physical map holds: not a resurrection of any earlier cycle.
        let live = handle(3)
            .upgrade()
            .expect("the last-created prototype must still be alive");
        assert!(
            std::sync::Arc::ptr_eq(&physical, &live),
            "the committed /example2 must be the last-created object, not an earlier cycle"
        );
    }

    /// The real `apply_function_by_name` path the bench drives, one worker: the committer-level
    /// probe already pinned 0 conflicts and lossless; this isolates the task layer.
    #[tokio::test]
    async fn contention_probe_sequential_increment_is_conflict_free() {
        const N: usize = 400;
        let vm = Vm::new(test_config());
        let code = indoc! { r#"
            int count = 0;

            void increment() {
                count = count + 1;
            }
        "# };
        let ctx = vm
            .initialize_string(code, "contention_probe_counter.c")
            .await
            .unwrap();
        let proc = ctx.process;
        let template = TaskTemplate::from(vm.global_state.clone());

        let before = vm.global_state.committer_stats().await.unwrap();
        for _ in 0..N {
            apply_function_by_name("increment", &[], proc.clone(), template.clone(), None)
                .await
                .unwrap()
                .unwrap();
        }
        let after = vm.global_state.committer_stats().await.unwrap();
        let final_val = match vm.global_state.committed_global(&proc, 0) {
            LpcRef::Int(n) => n,
            other => panic!("counter not an int: {other:?}"),
        };

        let commits = after.commits - before.commits;
        let conflicts = after.conflicts - before.conflicts;
        println!(
            "[probe:task-seq] commits={commits} conflicts={conflicts} final={final_val} (expect 0 conflicts, final={N})"
        );

        assert_eq!(commits, N, "one commit per apply");
        assert_eq!(conflicts, 0, "sequential applies must not conflict");
        assert_eq!(final_val.0, N as i64, "no lost updates");
    }

    /// The bench's 8-worker shape through the real task layer: conflicts must happen, and no updates
    /// may be lost (the invariant a throughput number can never show).
    #[tokio::test(flavor = "multi_thread", worker_threads = 8)]
    async fn contention_probe_concurrent_increment_loses_nothing() {
        const N: usize = 200; // per worker
        const WORKERS: usize = 8;
        let vm = Vm::new(test_config());
        let code = indoc! { r#"
            int count = 0;

            void increment() {
                count = count + 1;
            }
        "# };
        let ctx = vm
            .initialize_string(code, "contention_probe_counter.c")
            .await
            .unwrap();
        let proc = ctx.process;
        let template = TaskTemplate::from(vm.global_state.clone());

        let before = vm.global_state.committer_stats().await.unwrap();

        let mut set = tokio::task::JoinSet::new();
        for _ in 0..WORKERS {
            let proc = proc.clone();
            let template = template.clone();
            set.spawn(async move {
                for _ in 0..N {
                    apply_function_by_name("increment", &[], proc.clone(), template.clone(), None)
                        .await
                        .unwrap()
                        .unwrap();
                }
            });
        }
        while set.join_next().await.is_some() {}

        let after = vm.global_state.committer_stats().await.unwrap();
        let final_val = match vm.global_state.committed_global(&proc, 0) {
            LpcRef::Int(n) => n,
            other => panic!("counter not an int: {other:?}"),
        };

        let commits = after.commits - before.commits;
        let conflicts = after.conflicts - before.conflicts;
        let total = WORKERS * N;
        println!(
            "[probe:task-conc] commits={commits} conflicts={conflicts} final={final_val} (expect commits>={total}, conflicts>0, final={total})"
        );

        assert!(commits >= total, "every apply commits at least once");
        assert!(
            conflicts > 0,
            "8 concurrent global increments MUST conflict; 0 means contention is invisible"
        );
        assert_eq!(final_val.0, total as i64, "no lost updates");
    }

    /// The bench's `measure` pattern exactly — a fresh `multi_thread` runtime per worker count, N worker
    /// tasks of `apply_function_by_name` increments, a before/after `committer_stats` diff — plus the
    /// final committed counter (the lost-update check a throughput number can never show).
    #[test]
    fn contention_probe_measure_pattern_across_worker_counts() {
        const PER_WORKER: usize = 1024;
        for &workers in &[1usize, 4, 8] {
            let rt = tokio::runtime::Builder::new_multi_thread()
                .worker_threads(workers)
                .enable_all()
                .build()
                .unwrap();

            rt.block_on(async {
                let vm = Vm::new(test_config());
                let workload = &crate::bench_support::COUNTER;
                let (proc, template, timeout) =
                    crate::bench_support::setup_on(&vm, workload).await;

                let before = vm.global_state.committer_stats().await.unwrap();

                crate::bench_support::fan_out_applies(&template,
                    &proc,
                    workload.entry,
                    workers,
                    PER_WORKER,
                    timeout,
                 workload.indexed,
                )
                .await;

                let after = vm.global_state.committer_stats().await.unwrap();
                let final_val = match vm.global_state.committed_global(&proc, 0) {
                    LpcRef::Int(n) => n,
                    other => panic!("counter not an int: {other:?}"),
                };

                let commits = after.commits.saturating_sub(before.commits);
                let conflicts = after.conflicts.saturating_sub(before.conflicts);
                let total = workers * PER_WORKER;
                let rate = if commits > 0 {
                    conflicts as f64 / commits as f64
                } else {
                    0.0
                };
                println!(
                    "[probe:benchpat/{workers}] commits={commits} conflicts={conflicts} rate={rate:.4} final={0} (total_work={total})",
                    final_val.0
                );

                // The invariant the bench never checked: no lost updates.
                assert_eq!(
                    final_val.0,
                    total as i64,
                    "workers={workers}: counter must equal total work, not {total}"
                );
                // A single worker is sequential: zero conflicts expected.
                if workers == 1 {
                    assert_eq!(
                        conflicts, 0,
                        "1 worker is sequential; conflicts must be 0"
                    );
                }
            });
        }
    }

    #[tokio::test]
    async fn compile_from_path_does_not_run_create() {
        let root = TempLib::new("compile-only");
        std::fs::write(root.join("boom.c"), r#"void create() { throw("boom"); }"#).unwrap();
        let vm = Vm::new(temp_lib_config(&root));
        let path = LpcPath::new_in_game("/boom", "/", &*vm.global_state.config.lib_dir);

        assert!(vm.compile_from_path(&path).await.is_ok());
        assert!(
            vm.initialize_process_from_path(&path).await.is_err(),
            "initializing runs create, which throws"
        );
    }
}
