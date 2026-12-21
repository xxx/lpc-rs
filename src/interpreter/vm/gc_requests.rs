//! Explicit collections are batched after commit and serialized with the periodic collector.

use std::{
    collections::VecDeque,
    sync::{
        Weak,
        atomic::{AtomicI64, Ordering},
    },
    time::Duration,
};

use lpc_rs_errors::{LpcError, Result};
use parking_lot::Mutex;
use tokio::sync::Notify;
use tracing::warn;

use super::global_state::GlobalState;
use crate::interpreter::process::Process;

const HISTORY: usize = 64;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Status {
    Queued,
    Running,
    Succeeded(usize),
    Failed,
}

#[derive(Debug)]
struct Request {
    id: i64,
    caller: Weak<Process>,
    status: Status,
}

#[derive(Debug, Default)]
pub(crate) struct GcRequests {
    next: AtomicI64,
    entries: Mutex<VecDeque<Request>>,
    pub(super) ready: Notify,
}

impl GcRequests {
    pub(crate) fn mint_id(&self) -> Result<i64> {
        self.next
            .try_update(Ordering::Relaxed, Ordering::Relaxed, |n| n.checked_add(1))
            .map(|n| n + 1)
            .map_err(|_| LpcError::runtime("garbage collection request IDs exhausted"))
    }

    pub(crate) fn enqueue(&self, id: i64, caller: Weak<Process>) {
        let mut entries = self.entries.lock();
        if entries.len() == HISTORY {
            entries.pop_front();
        }
        entries.push_back(Request {
            id,
            caller,
            status: Status::Queued,
        });
        self.ready.notify_one();
    }

    pub(crate) fn get(&self, id: i64, caller: &Weak<Process>) -> Option<Status> {
        self.entries
            .lock()
            .iter()
            .find(|r| r.id == id && r.caller.ptr_eq(caller))
            .map(|r| r.status)
    }

    // Requests committed during this pass need a fresh snapshot in the next one.
    pub(super) fn start_batch(&self) -> bool {
        let mut pending = false;
        for request in self.entries.lock().iter_mut() {
            if request.status == Status::Queued {
                request.status = Status::Running;
                pending = true;
            }
        }
        pending
    }

    pub(super) fn finish(&self, status: Status) {
        for request in self.entries.lock().iter_mut() {
            if request.status == Status::Running {
                request.status = status;
            }
        }
    }
}

impl GlobalState {
    pub(super) async fn run_requested_gc(&self) {
        let result = self.collect_and_purge().await;
        let status = match result {
            Ok(reclaimed) => Status::Succeeded(reclaimed),
            Err(error) => {
                warn!(target: "lpc_rs::gc", %error, "requested garbage collection failed");
                Status::Failed
            }
        };
        self.gc_requests.finish(status);
    }

    async fn collect_and_purge(&self) -> Result<usize> {
        let report = self
            .gc_when_quiet(20, Duration::from_millis(100))
            .await?
            .map_err(|refused| LpcError::runtime(refused.to_string()))?;
        // Resident memory can still include dirty pages after a successful sweep.
        tokio::task::spawn_blocking(lpc_rs_jemalloc::purge)
            .await
            .map_err(|e| LpcError::runtime(format!("purge worker: {e}")))?
            .map_err(|e| LpcError::runtime(format!("jemalloc purge: {e}")))?;
        Ok(report.reclaimed)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        interpreter::{stm::start_txn, vm::Vm},
        test_support::test_config,
    };

    #[test]
    fn overlapping_commits_wait_for_the_next_batch_and_history_is_bounded() {
        let queue = GcRequests::default();
        let owner = Weak::new();
        queue.enqueue(1, owner.clone());
        queue.enqueue(2, owner.clone());
        assert!(queue.start_batch());
        queue.enqueue(3, owner.clone());
        queue.finish(Status::Succeeded(5));
        assert_eq!(queue.get(1, &owner), Some(Status::Succeeded(5)));
        assert_eq!(queue.get(2, &owner), Some(Status::Succeeded(5)));
        assert_eq!(queue.get(3, &owner), Some(Status::Queued));
        for id in 4..=HISTORY as i64 + 1 {
            queue.enqueue(id, owner.clone());
        }
        assert_eq!(queue.get(1, &owner), None);
        assert_eq!(queue.get(2, &owner), Some(Status::Succeeded(5)));
    }

    #[tokio::test(start_paused = true)]
    async fn a_pinned_snapshot_leads_to_a_failed_request() {
        let vm = Vm::new(test_config());
        let state = &vm.global_state;
        let _pin = start_txn(&state.committer_tx).await.unwrap();
        state.gc_requests.enqueue(1, Weak::new());
        assert!(state.gc_requests.start_batch());
        state.run_requested_gc().await;
        assert_eq!(state.gc_requests.get(1, &Weak::new()), Some(Status::Failed));
    }
}
