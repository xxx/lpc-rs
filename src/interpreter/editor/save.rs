use std::{
    io,
    path::{Path, PathBuf},
    sync::{Arc, Weak},
};

use lpc_rs_core::lpc_path::ResolvedPath;
use lpc_rs_errors::Result;
use tokio::{
    runtime::Handle,
    sync::{Notify, mpsc::UnboundedSender, watch},
};

use super::{Editor, Source, buffer::MAX_BYTES};
use crate::{
    interpreter::{
        file_view::{Seen, on_disk_bounded},
        stm::{
            AttemptBody, CommitProtocol, Conflict, Effect, LiveSnapshot, Transaction, VarId,
            commit_changeset, replace_file, start_txn,
        },
        task_context::TaskContext,
        vm::global_state::GlobalState,
    },
    telnet::ops::ConnectionOp,
};

#[derive(Debug)]
pub(crate) struct Save {
    owner: VarId,
    editor: VarId,
    path: ResolvedPath,
    target: PathBuf,
    expected: Option<Arc<str>>,
    contents: Arc<str>,
    quit: bool,
}

impl Save {
    pub(super) async fn new(
        owner: VarId,
        editor: VarId,
        path: ResolvedPath,
        expected: Option<Arc<str>>,
        contents: String,
        quit: bool,
    ) -> io::Result<Self> {
        let target = resolve_target(path.server()).await?;
        Ok(Self {
            owner,
            editor,
            path,
            target,
            expected,
            contents: contents.into(),
            quit,
        })
    }

    pub(super) fn stage(
        self,
        ctx: &TaskContext,
        channel: Option<UnboundedSender<ConnectionOp>>,
    ) -> bool {
        ctx.txn().with(|txn| {
            let cell = ctx.global_state.editor_saves;
            if !txn.reserve_editor_save(cell, &self.target) {
                return false;
            }
            let ready = Arc::new(Notify::new());
            let gate = Arc::new(DeliveryGate(ready.clone()));
            let (done, wait) = watch::channel(false);
            txn.publish_editor_save(Arc::new(Publication {
                save: Arc::new(self),
                channel,
                global: Arc::downgrade(&ctx.global_state),
                runtime: Handle::current(),
                ready,
                done,
            }));
            txn.record_effect(Effect::EditorSave(Delivery { gate, wait }));
            true
        })
    }

    async fn write(&self) -> io::Result<()> {
        let permissions = match tokio::fs::symlink_metadata(&self.target).await {
            Ok(metadata) if metadata.is_file() => Some(metadata.permissions()),
            Ok(_) => return Err(io::Error::other("file changed or already exists")),
            Err(error) if error.kind() == io::ErrorKind::NotFound => None,
            Err(error) => return Err(error),
        };
        let matches = match (&self.expected, &permissions) {
            (Some(expected), Some(_)) => match on_disk_bounded(&self.target, MAX_BYTES).await? {
                Seen::File(current) => current == expected.as_bytes(),
                _ => false,
            },
            (None, None) => true,
            _ => false,
        };
        if !matches {
            return Err(io::Error::other("file changed or already exists"));
        }
        replace_file(&self.target, &self.contents, permissions).await
    }

    async fn deliver(
        self: Arc<Self>,
        global: &GlobalState,
        channel: Option<UnboundedSender<ConnectionOp>>,
    ) {
        let result = self.write().await;
        let message = match &result {
            Ok(()) => format!("{} written.\n", self.path.name()),
            Err(error) => format!("{}: save failed: {error}\n", self.path.name()),
        };
        let mut completion = Completion {
            save: self,
            reservations: global.editor_saves,
            result: result.is_ok(),
            message,
            channel,
            changes: None,
            active: false,
        };
        let (committed, _) = global.attempt_runner.run(&mut completion).await;
        if let Err(error) = committed {
            global
                .config
                .debug_log(format!("editor save completion: {error}"))
                .await;
        }
    }
}

async fn resolve_target(path: &Path) -> io::Result<PathBuf> {
    let name = path
        .file_name()
        .ok_or_else(|| io::Error::other("editor save requires a filename"))?;
    let parent = path
        .parent()
        .ok_or_else(|| io::Error::other("editor save requires a directory"))?;
    for ancestor in parent.ancestors() {
        match tokio::fs::canonicalize(ancestor).await {
            Ok(resolved) => {
                let suffix = parent.strip_prefix(ancestor).map_err(io::Error::other)?;
                return Ok(resolved.join(suffix).join(name));
            }
            Err(error) if error.kind() == io::ErrorKind::NotFound => {}
            Err(error) => return Err(error),
        }
    }
    Err(io::Error::from(io::ErrorKind::NotFound))
}

#[derive(Debug)]
pub(crate) struct Publication {
    save: Arc<Save>,
    channel: Option<UnboundedSender<ConnectionOp>>,
    global: Weak<GlobalState>,
    runtime: Handle,
    ready: Arc<Notify>,
    done: watch::Sender<bool>,
}

impl Publication {
    pub(crate) fn apply(self: Arc<Self>) {
        let runtime = self.runtime.clone();
        runtime.spawn(async move {
            self.ready.notified().await;
            if let Some(global) = self.global.upgrade() {
                self.save
                    .clone()
                    .deliver(&global, self.channel.clone())
                    .await;
            }
            self.done.send_replace(true);
        });
    }
}

#[derive(Debug)]
struct DeliveryGate(Arc<Notify>);

impl Drop for DeliveryGate {
    fn drop(&mut self) {
        self.0.notify_one();
    }
}

#[derive(Debug, Clone)]
pub(crate) struct Delivery {
    gate: Arc<DeliveryGate>,
    wait: watch::Receiver<bool>,
}

impl Delivery {
    pub(crate) async fn flush(mut self) {
        self.gate.0.notify_one();
        let _ = self.wait.wait_for(|done| *done).await;
    }
}

struct Completion {
    save: Arc<Save>,
    reservations: VarId,
    result: bool,
    message: String,
    channel: Option<UnboundedSender<ConnectionOp>>,
    changes: Option<crate::interpreter::stm::Changeset>,
    active: bool,
}

#[async_trait::async_trait]
impl AttemptBody for Completion {
    async fn begin_attempt(
        &mut self,
        tx: &flume::Sender<CommitProtocol>,
    ) -> Result<Option<LiveSnapshot>> {
        let live = start_txn(tx).await?;
        let mut txn = Transaction::new(live.inner.clone());
        txn.release_editor_save(self.reservations, &self.save.target);
        let current = txn
            .read_editor(self.save.owner)
            .filter(|editor| editor.id == self.save.editor);
        self.active = current.is_some();
        if let Some(current) = current {
            if self.result && self.save.quit {
                txn.drop_var(self.save.owner);
            } else {
                let mut editor: Editor = (*current).clone();
                editor.pending = false;
                if self.result {
                    editor.buffer.dirty = false;
                    editor.source = Some(Source {
                        path: self.save.path.clone(),
                        contents: Some(self.save.contents.clone()),
                    });
                }
                if editor.interactive.is_none() {
                    editor.notice.clone_from(&self.message);
                }
                txn.write_editor(self.save.owner, editor);
            }
        }
        self.changes = Some(txn.take_changeset());
        Ok(Some(live))
    }

    async fn commit_phase(
        &mut self,
        tx: &flume::Sender<CommitProtocol>,
        _live: LiveSnapshot,
    ) -> Result<(std::result::Result<(), Conflict>, Vec<Effect>)> {
        let changes = self
            .changes
            .take()
            .ok_or_else(|| lpc_rs_errors::lpc_bug!("editor save completion has no changeset"))?;
        Ok((commit_changeset(tx, changes).await?, Vec::new()))
    }

    async fn deliver(&mut self, _effects: Vec<Effect>) -> Result<()> {
        if self.active
            && let Some(channel) = &self.channel
        {
            let _ = channel.send(ConnectionOp::SendMessage(std::mem::take(&mut self.message)));
        }
        Ok(())
    }
}
