use std::sync::Arc;

use crate::{
    interpreter::{
        CommittedReader,
        lpc_ref::LpcRef,
        stm::{AttemptRunner, CommitProtocol},
        vm::global_state::GlobalState,
    },
    test_support::test_config,
};

#[derive(Clone, Copy, Debug)]
enum Pause {
    Resolution,
    Execution,
    Commit,
}

const BORROWED: &str = r#""/other"->pointer()"#;
const LAZY: &str = r#"&call_other("/other", "tick")"#;

/// Hold one request from the firing while destruction commits on the real committer.
async fn fire_during_destruction(scheduled: &str, victim: &str, pause: Pause) -> LpcRef {
    let (tx, _rx) = tokio::sync::mpsc::channel(8);
    let mut gs = Arc::new(GlobalState::new(test_config(), tx));
    let master = gs
        .initialize_process_from_code(
            "/secure/master.c",
            r#"
                int reports;
                int valid_destruct() { return 1; }
                void error_handler(mapping e) { reports++; }
            "#,
        )
        .await
        .unwrap()
        .context
        .process;
    let other = if scheduled == LAZY {
        gs.object_space
            .create_process_from_code(
                "/other.c",
                "int runs; void create() { runs++; } void tick() { runs++; }",
            )
            .await
            .unwrap()
    } else {
        gs.initialize_process_from_code(
            "/other.c",
            "int runs; void tick() { runs++; } function pointer() { return tick; }",
        )
        .await
        .unwrap()
        .context
        .process
    };
    gs.initialize_process_from_code(
        "/owner.c",
        format!(
            r#"
            void tick() {{ "/other"->tick(); }}
            void create() {{ call_out({scheduled}, 100); }}
        "#
        ),
    )
    .await
    .unwrap();
    let id = gs.with_call_outs(|q| q.queue().values().next().unwrap().id);
    let (proxy, requests) = flume::unbounded();
    let watch = gs.attempt_runner.commit_watch();
    Arc::get_mut(&mut gs)
        .unwrap()
        .set_attempt_runner(Arc::new(AttemptRunner::new(proxy, watch)));
    let mut firing = gs.prioritize_call_out(id).await;
    let mut resolving = true;
    let held = loop {
        let request = tokio::select! {
            result = &mut firing => panic!("firing ended before {pause:?}: {result:?}"),
            request = requests.recv_async() => request.unwrap(),
        };
        match (&request, pause) {
            (CommitProtocol::Start { .. }, Pause::Resolution) => break request,
            (CommitProtocol::Start { .. }, Pause::Execution) if !resolving => break request,
            (CommitProtocol::Commit { .. }, Pause::Commit) => break request,
            (CommitProtocol::Start { .. }, _) => resolving = false,
            _ => {}
        }
        gs.committer_tx.send(request).unwrap();
    };
    let actual = gs.committer_tx.clone();
    let forward = tokio::spawn(async move {
        while let Ok(request) = requests.recv_async().await {
            actual.send(request).unwrap();
        }
    });
    gs.initialize_process_from_code(
        "/killer.c",
        format!(r#"void create() {{ destruct(find_object("{victim}")); }}"#),
    )
    .await
    .unwrap();
    assert!(gs.object_space.lookup(victim).is_none());
    gs.committer_tx.send(held).unwrap();
    firing.await.unwrap();
    forward.abort();
    assert!(gs.with_call_outs(|q| q.is_empty()));
    if matches!(pause, Pause::Commit) {
        assert_eq!(gs.attempt_telemetry().conflicts, 1);
    }
    assert_eq!(
        gs.committed_global(&other, 0),
        0usize,
        "callback effects escaped at {pause:?}"
    );
    gs.committed_global(&master, 0)
}

#[tokio::test]
async fn destruction_during_pointer_resolution_cancels_the_firing() {
    assert_eq!(
        fire_during_destruction("tick", "/owner", Pause::Resolution).await,
        0usize
    );
}

#[tokio::test]
async fn destruction_after_dequeue_cancels_the_firing() {
    assert_eq!(
        fire_during_destruction("tick", "/owner", Pause::Execution).await,
        0usize
    );
}

#[tokio::test]
async fn destruction_before_commit_cancels_the_retry() {
    assert_eq!(
        fire_during_destruction("tick", "/owner", Pause::Commit).await,
        0usize
    );
}

#[tokio::test]
async fn a_live_pointer_does_not_outlive_its_timer_owner() {
    for pause in [Pause::Execution, Pause::Commit] {
        assert_eq!(
            fire_during_destruction(BORROWED, "/owner", pause).await,
            0usize
        );
    }
}

#[tokio::test]
async fn a_cancelled_timer_skips_receiver_initialization() {
    assert_eq!(
        fire_during_destruction(LAZY, "/owner", Pause::Execution).await,
        0usize
    );
}

#[tokio::test]
async fn a_live_timer_owner_still_gets_a_dead_pointer_error() {
    for pause in [Pause::Resolution, Pause::Execution] {
        assert_eq!(
            fire_during_destruction(BORROWED, "/other", pause).await,
            1usize
        );
    }
}
