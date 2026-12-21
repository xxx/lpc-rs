//! Physical side effects that a task must deliver exactly once, after its
//! transaction commits.
//!
//! A task that writes output mid-attempt records an [`Effect`] on its
//! transaction instead of delivering it: the delivery would be physical and
//! irreversible, but the attempt itself may still be rejected. On a rejected
//! attempt the log is dropped with the attempt, and the re-run records the
//! effects fresh; on a successful commit the retry loop takes and flushes the
//! log. Either way each committed attempt's effects fire exactly once, and an
//! aborted attempt emits nothing.
//!
//! Every variant carries a fully materialized payload captured at record
//! time: a debug-log message is already a formatted `String`, a socket op
//! carries its own send channel. Flushing never re-resolves a transactional
//! cell, so an effect can never observe end-of-transaction state.

use std::{
    path::{Path, PathBuf},
    sync::{
        Arc,
        atomic::{AtomicU64, Ordering},
    },
};

use lpc_rs_core::lpc_path::ResolvedPath;

use tokio::{
    io::{AsyncSeekExt, AsyncWriteExt},
    sync::mpsc::UnboundedSender,
};

use tracing::debug;

use crate::{
    interpreter::{
        lpc_ref::LpcRef,
        process::Process,
        vm::{global_state::GlobalState, vm_op::VmOp},
    },
    telnet::{connection::Connection, ops::ConnectionOp},
};

/// A fully materialized, not-yet-scheduled call out. Everything the physical
/// materialization needs is captured at record time: the owner process, the
/// function, the timing, and the explicit ID. The flush never re-resolves a
/// transactional value.
#[derive(Clone)]
pub struct CallOutSchedule {
    /// The call out's explicit ID, minted at record time.
    pub id: u64,
    /// The process the `call_out` was called from. Held weakly (as in the
    /// physical [`CallOut`]); the owner is kept alive by its commit into the
    /// object space, so no strong ref is needed across the flush.
    pub process: std::sync::Weak<Process>,
    /// The command giver captured at scheduling, without retaining a destructed object.
    pub player: Option<std::sync::Weak<Process>>,
    /// The function to run.
    pub func_ref: LpcRef,
    /// The delay before the first run.
    pub delay: chrono::Duration,
    /// The repeat interval, if this is a repeating call out.
    pub repeat: Option<chrono::Duration>,
}

impl std::fmt::Debug for CallOutSchedule {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("CallOutSchedule")
            .field("id", &self.id)
            .field("func_ref", &self.func_ref)
            .field("delay", &self.delay)
            .field("repeat", &self.repeat)
            .finish()
    }
}

/// Ordinal for `WriteFile`'s temp file name, so two concurrent flushes of
/// the same path never collide.
static NEXT_TEMP: AtomicU64 = AtomicU64::new(0);

/// One physical side effect pending delivery.
#[derive(Clone)]
pub(crate) enum Effect {
    /// A line for the in-game debug log (where unreceived `write`s go).
    DebugLog(String),
    /// Stop a committed registration and wake its delivery worker.
    StopSnoop(Arc<crate::interpreter::snooping::Registration>),
    /// A warning emitted only by the committed attempt.
    Warning(String),

    /// A socket operation, with the channel it must be sent on. The op is
    /// `Clone`, so this is a copy of what the efun would have sent directly.
    Socket {
        op: ConnectionOp,
        tx: UnboundedSender<ConnectionOp>,
    },

    /// A deferred object-space insert: the `Process` and its physical key,
    /// materialized at record time. Applied to the `ObjectSpace` at commit.
    InsertObject {
        key: String,
        process: std::sync::Arc<Process>,
    },

    /// A deferred object-space removal of `process` under its key, applied at
    /// commit; a newer object under the key stays.
    RemoveObject {
        key: String,
        process: std::sync::Arc<Process>,
    },

    /// A deferred call-out scheduling: the timer task is spawned and the
    /// entry pushed into the queue only when the attempt commits. An
    /// aborted attempt's record is dropped with the attempt, so no timer
    /// is spawned and nothing is enqueued for work that never happened.
    ScheduleCallOut(CallOutSchedule),

    /// A deferred call-out cancellation: a committed call out whose ID
    /// matches this one is removed from the queue at flush. A no-op if it
    /// is already gone (e.g. it already fired and removed itself).
    CancelCallOut {
        id: u64,
    },

    /// Cancel all work owned by the retired instance, including delayed scheduling.
    CancelProcessCallOuts(Arc<Process>),

    /// The physical half of a handover: the connection cell on `new_process`
    /// committed with the owning task; the flush points `connection`'s
    /// back-reference at `new_process` and announces `Attached` on it.
    Exec {
        new_process: Arc<Process>,
        connection: Arc<Connection>,
    },

    /// A connection's end — its holder destructed, or displaced by `exec`:
    /// the back-reference is cleared and the connection is told to close
    /// behind everything queued to it, `message` included. The close rides
    /// the connection's own channel so its task finishes the flush it may be
    /// running before it exits.
    Disconnect {
        connection: Arc<Connection>,
        message: Option<String>,
    },

    /// `write_file`'s append, applied once the attempt commits.
    AppendFile {
        path: ResolvedPath,
        contents: String,
    },

    /// Whole-file replacement through a uniquely named temporary sibling renamed over the target.
    WriteFile {
        path: ResolvedPath,
        contents: String,
    },

    EditorSave(crate::interpreter::editor::Delivery),

    /// `write_bytes`'s overwrite from byte `start`, applied once the attempt commits.
    WriteBytes {
        path: ResolvedPath,
        start: u64,
        contents: Vec<u8>,
    },

    /// `write_chars`'s replacement at character `start`, decoded at commit after earlier writes.
    ReplaceChars {
        path: ResolvedPath,
        start: usize,
        contents: String,
    },

    /// `shutdown(code)` committed: the main loop is told to leave with
    /// `code`.
    Shutdown {
        code: i32,
    },

    GarbageCollection {
        id: i64,
        caller: std::sync::Weak<Process>,
    },

    /// Start authorized recompilation only after the requesting attempt commits.
    ObjectUpdate(Arc<crate::interpreter::vm::object_update::UpdateRequest>),

    /// `rm`'s unlink, applied once the attempt commits.
    RemoveFile {
        path: ResolvedPath,
    },

    /// `mkdir`'s directory creation, applied once the attempt commits.
    CreateDir {
        path: ResolvedPath,
    },

    /// `rmdir`'s empty-directory removal, applied once the attempt commits.
    RemoveDir {
        path: ResolvedPath,
    },

    /// `rename`'s move to `to`, applied once the attempt commits.
    Rename {
        path: ResolvedPath,
        to: ResolvedPath,
    },
}

/// One of a task's own pending changes to a file, in the form its reads
/// apply over the disk (see `file_view::read_through`).
#[derive(Debug, Clone)]
pub(crate) enum PendingFileOp {
    /// The whole file becomes `contents`.
    Replace(String),
    /// `contents` follows what is there (a missing file is created).
    Append(String),
    /// The file is gone.
    Remove,
    /// `contents` overwrites the bytes from `start`, a missing file stays missing.
    WriteBytes { start: u64, contents: Vec<u8> },
    /// `contents` replaces its own count of characters from character `start`.
    ReplaceChars { start: usize, contents: String },
    /// The file is what is on disk at `from` (a rename's source).
    CopyOf(ResolvedPath),
    /// The path becomes a directory.
    MakeDir,
    /// The directory is gone.
    RemoveDir,
}

impl Effect {
    /// Whether this effect changes `server`, without copying its payload.
    pub(crate) fn affects_file(&self, server: &std::path::Path) -> bool {
        match self {
            Self::WriteFile { path, .. }
            | Self::AppendFile { path, .. }
            | Self::RemoveFile { path }
            | Self::WriteBytes { path, .. }
            | Self::ReplaceChars { path, .. }
            | Self::CreateDir { path }
            | Self::RemoveDir { path } => path.server() == server,
            Self::Rename { path, to } => path.server() == server || to.server() == server,
            _ => false,
        }
    }

    /// This effect's change to the file at `server`, if it touches it.
    pub(crate) fn pending_file_op(&self, server: &std::path::Path) -> Option<PendingFileOp> {
        match self {
            Effect::WriteFile { path, contents, .. } if path.server() == server => {
                Some(PendingFileOp::Replace(contents.clone()))
            }
            Effect::AppendFile { path, contents, .. } if path.server() == server => {
                Some(PendingFileOp::Append(contents.clone()))
            }
            Effect::RemoveFile { path, .. } if path.server() == server => {
                Some(PendingFileOp::Remove)
            }
            Effect::WriteBytes {
                path,
                start,
                contents,
                ..
            } if path.server() == server => Some(PendingFileOp::WriteBytes {
                start: *start,
                contents: contents.clone(),
            }),
            Effect::ReplaceChars {
                path,
                start,
                contents,
                ..
            } if path.server() == server => Some(PendingFileOp::ReplaceChars {
                start: *start,
                contents: contents.clone(),
            }),
            Effect::CreateDir { path, .. } if path.server() == server => {
                Some(PendingFileOp::MakeDir)
            }
            Effect::RemoveDir { path, .. } if path.server() == server => {
                Some(PendingFileOp::RemoveDir)
            }
            Effect::Rename { path, .. } if path.server() == server => Some(PendingFileOp::Remove),
            Effect::Rename { path, to, .. } if to.server() == server => {
                Some(PendingFileOp::CopyOf(path.clone()))
            }
            _ => None,
        }
    }

    /// Deliver this effect physically. Object effects go to the passed
    /// state's `ObjectSpace` (the committer's physical map); the others to
    /// config / their own channel. The call-out lock is held only for the
    /// synchronous materialize/remove, never across an await.
    pub(crate) async fn flush(self, global_state: &GlobalState) {
        match self {
            Self::DebugLog(msg) => global_state.config.debug_log(msg).await,
            Self::StopSnoop(registration) => registration.close(),
            Self::Warning(msg) => {
                tracing::warn!("{msg}");
                global_state
                    .config
                    .debug_log(format!("warning: {msg}"))
                    .await;
            }
            Self::Socket { op, tx } => {
                let _ = tx.send(op);
            }
            Self::InsertObject { key, process } => {
                global_state.object_space.apply_insert(&key, process);
            }
            Self::RemoveObject { key, process } => {
                global_state.object_space.apply_remove(&key, &process);
            }
            Self::ScheduleCallOut(schedule) => {
                let mut calls = global_state.call_outs().write();
                if let Some(owner) = schedule.process.upgrade() {
                    if owner.call_outs_retired.load(Ordering::Relaxed) {
                        return;
                    }
                    let space = &global_state.object_space;
                    let key = space.process_key(&owner);
                    // Bootstrap owners need the same path cell a concurrent destruct will invalidate.
                    if owner.physical.load(Ordering::Acquire) {
                        owner.cell.get_or_init(|| space.cell_id(&key));
                    }
                    if space.is_system_key(&key)
                        && !space
                            .lookup(&key)
                            .is_some_and(|live| Arc::ptr_eq(&live, &owner))
                    {
                        return;
                    }
                } else {
                    return;
                }
                calls.materialize(schedule);
            }
            Self::CancelProcessCallOuts(owner) => {
                let mut calls = global_state.call_outs().write();
                owner.call_outs_retired.store(true, Ordering::Relaxed);
                let weak = Arc::downgrade(&owner);
                let ids: Vec<_> = calls
                    .queue()
                    .iter()
                    .filter_map(|(_, call)| call.process().ptr_eq(&weak).then_some(call.id))
                    .collect();
                for id in ids {
                    calls.remove_by_id(id);
                }
            }
            Self::CancelCallOut { id } => {
                global_state.call_outs().write().remove_by_id(id);
            }
            Self::Exec {
                new_process,
                connection,
            } => {
                connection.set_body(Some(new_process));
                let _ = connection.send(ConnectionOp::Attached);
                // The client dropped between this exec's commit and now:
                // unbind the body the connection just reached.
                if connection.is_dead() {
                    global_state.detach(&connection, None).await;
                }
            }
            Self::Disconnect {
                connection,
                message,
            } => global_state.release(&connection, message),
            Self::AppendFile { path, contents } => {
                let appended = async {
                    let mut file = tokio::fs::OpenOptions::new()
                        .append(true)
                        .create(true)
                        .open(path.server())
                        .await?;
                    file.write_all(contents.as_bytes()).await?;
                    file.flush().await
                }
                .await;
                if let Err(e) = appended {
                    global_state
                        .config
                        .debug_log(format!("write_file: {path}: {e}"))
                        .await;
                }
            }
            Self::WriteFile { path, contents } => {
                if let Err(e) = replace_file(path.server(), &contents, None).await {
                    global_state
                        .config
                        .debug_log(format!("save file: {path}: {e}"))
                        .await;
                }
            }
            Self::EditorSave(delivery) => delivery.flush().await,
            Self::GarbageCollection { id, caller } => global_state.gc_requests.enqueue(id, caller),
            Self::ObjectUpdate(request) => {
                let id = request.id;
                global_state.updates.enqueue(request.clone());
                if global_state
                    .tx
                    .send(VmOp::ObjectUpdate(request))
                    .await
                    .is_err()
                {
                    global_state.updates.finish(
                        id,
                        Err(lpc_rs_errors::LpcError::runtime(
                            "object update: VM channel closed",
                        )),
                    );
                }
            }
            Self::Shutdown { code } => {
                if global_state.tx.send(VmOp::Shutdown(code)).await.is_err() {
                    debug!("shutdown({code}) committed after the main loop left");
                }
            }
            Self::WriteBytes {
                path,
                start,
                contents,
            } => {
                let written = async {
                    let mut file = tokio::fs::OpenOptions::new()
                        .write(true)
                        .open(path.server())
                        .await?;
                    file.seek(std::io::SeekFrom::Start(start)).await?;
                    file.write_all(&contents).await?;
                    file.flush().await
                }
                .await;
                if let Err(e) = written {
                    global_state
                        .config
                        .debug_log(format!("write_bytes: {path}: {e}"))
                        .await;
                }
            }
            Self::ReplaceChars {
                path,
                start,
                contents,
            } => {
                let written = async {
                    let text = String::from_utf8(tokio::fs::read(path.server()).await?)
                        .map_err(|_| std::io::Error::other("not UTF-8"))?;
                    let mut out = String::with_capacity(text.len() + contents.len());
                    let mut chars = text.chars();
                    out.extend(chars.by_ref().take(start));
                    out.push_str(&contents);
                    out.extend(chars.skip(contents.chars().count()));
                    tokio::fs::write(path.server(), out).await
                }
                .await;
                if let Err(e) = written {
                    global_state
                        .config
                        .debug_log(format!("write_chars: {path}: {e}"))
                        .await;
                }
            }
            Self::RemoveFile { path } => {
                if let Err(e) = tokio::fs::remove_file(path.server()).await {
                    global_state
                        .config
                        .debug_log(format!("rm: {path}: {e}"))
                        .await;
                }
            }
            Self::CreateDir { path } => {
                if let Err(e) = tokio::fs::create_dir(path.server()).await {
                    global_state
                        .config
                        .debug_log(format!("mkdir: {path}: {e}"))
                        .await;
                }
            }
            Self::RemoveDir { path } => {
                if let Err(e) = tokio::fs::remove_dir(path.server()).await {
                    global_state
                        .config
                        .debug_log(format!("rmdir: {path}: {e}"))
                        .await;
                }
            }
            Self::Rename { path, to } => {
                if let Err(e) = tokio::fs::rename(path.server(), to.server()).await {
                    global_state
                        .config
                        .debug_log(format!("rename: {path}: {e}"))
                        .await;
                }
            }
        }
    }
}

async fn create_replacement(
    path: &Path,
    permissions: Option<&std::fs::Permissions>,
    sequence: &AtomicU64,
) -> std::io::Result<(PathBuf, tokio::fs::File)> {
    use std::io::{Error, ErrorKind};

    let mut options = tokio::fs::OpenOptions::new();
    options.write(true).create_new(true);
    #[cfg(unix)]
    if permissions.is_some() {
        options.mode(0);
    }
    #[cfg(not(unix))]
    let _ = permissions;

    for _ in 0..32 {
        let n = sequence.fetch_add(1, Ordering::Relaxed);
        let mut temp = path.as_os_str().to_owned();
        temp.push(format!(".{n}.tmp"));
        let temp = PathBuf::from(temp);
        match options.open(&temp).await {
            Ok(file) => return Ok((temp, file)),
            Err(error) if error.kind() == ErrorKind::AlreadyExists => continue,
            Err(error) => return Err(error),
        }
    }
    Err(Error::new(
        ErrorKind::AlreadyExists,
        "all temporary filenames are occupied",
    ))
}

pub(crate) async fn replace_file(
    path: &Path,
    contents: &str,
    permissions: Option<std::fs::Permissions>,
) -> std::io::Result<()> {
    let (temp, mut file) = create_replacement(path, permissions.as_ref(), &NEXT_TEMP).await?;
    let written = async {
        file.write_all(contents.as_bytes()).await?;
        file.flush().await?;
        if let Some(permissions) = permissions {
            file.set_permissions(permissions).await?;
        }
        drop(file);
        tokio::fs::rename(&temp, path).await
    }
    .await;
    if written.is_err() {
        let _ = tokio::fs::remove_file(&temp).await;
    }
    written
}

/// Deliver a batch of effects in order. The retry loop calls this after a
/// successful commit; a rejected attempt's batch is never delivered.
pub(crate) async fn flush_effects(global_state: &GlobalState, effects: Vec<Effect>) {
    for effect in effects {
        effect.flush(global_state).await;
    }
}

// Manual so the channel and the process payloads stay out of the output.
impl std::fmt::Debug for Effect {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::DebugLog(msg) => f.debug_tuple("DebugLog").field(msg).finish(),
            Self::StopSnoop(registration) => {
                f.debug_tuple("StopSnoop").field(&registration.id).finish()
            }
            Self::Warning(msg) => f.debug_tuple("Warning").field(msg).finish(),
            Self::Socket { op, .. } => f.debug_tuple("Socket").field(op).finish(),
            Self::InsertObject { key, .. } => f.debug_tuple("InsertObject").field(key).finish(),
            Self::RemoveObject { key, .. } => f.debug_tuple("RemoveObject").field(key).finish(),
            Self::ScheduleCallOut(schedule) => {
                f.debug_tuple("ScheduleCallOut").field(schedule).finish()
            }
            Self::CancelProcessCallOuts(owner) => f
                .debug_tuple("CancelProcessCallOuts")
                .field(&owner.filename())
                .finish(),
            Self::CancelCallOut { id } => f.debug_tuple("CancelCallOut").field(id).finish(),
            Self::Exec { .. } => f.debug_tuple("Exec").finish(),
            Self::Disconnect { message, .. } => f.debug_tuple("Disconnect").field(message).finish(),
            Self::AppendFile { path, .. } => f.debug_tuple("AppendFile").field(path).finish(),
            Self::WriteFile { path, .. } => f.debug_tuple("WriteFile").field(path).finish(),
            Self::EditorSave(_) => f.write_str("EditorSave"),
            Self::WriteBytes { path, .. } => f.debug_tuple("WriteBytes").field(path).finish(),
            Self::ReplaceChars { path, .. } => f.debug_tuple("ReplaceChars").field(path).finish(),
            Self::GarbageCollection { id, .. } => {
                f.debug_tuple("GarbageCollection").field(id).finish()
            }
            Self::Shutdown { code } => f.debug_tuple("Shutdown").field(code).finish(),
            Self::ObjectUpdate(request) => {
                f.debug_tuple("ObjectUpdate").field(&request.id).finish()
            }
            Self::RemoveFile { path, .. } => f.debug_tuple("RemoveFile").field(path).finish(),
            Self::CreateDir { path, .. } => f.debug_tuple("CreateDir").field(path).finish(),
            Self::RemoveDir { path, .. } => f.debug_tuple("RemoveDir").field(path).finish(),
            Self::Rename { path, .. } => f.debug_tuple("Rename").field(path).finish(),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::telnet::ops::ConnectionOp;

    fn global_state() -> GlobalState {
        let (vm_tx, _vm_rx) = tokio::sync::mpsc::channel(16);
        GlobalState::new(crate::test_support::test_config(), vm_tx)
    }

    #[test]
    fn diagnostics_identify_scheduled_work_without_process_payloads() {
        let owner = Arc::new(Process::default());
        let schedule = CallOutSchedule {
            id: 42,
            process: Arc::downgrade(&owner),
            player: Some(Arc::downgrade(&owner)),
            func_ref: 7.into(),
            delay: chrono::Duration::seconds(2),
            repeat: Some(chrono::Duration::seconds(3)),
        };
        let diagnostic = format!("{schedule:?}");
        assert!(diagnostic.starts_with("CallOutSchedule {"));
        for field in [
            "id: 42".to_owned(),
            format!("func_ref: {:?}", schedule.func_ref),
            format!("delay: {:?}", schedule.delay),
            format!("repeat: {:?}", schedule.repeat),
        ] {
            assert!(diagnostic.contains(&field), "{diagnostic}");
        }
        assert!(!diagnostic.contains("process:"));
        assert!(!diagnostic.contains("player:"));
        assert_eq!(
            format!("{:?}", Effect::ScheduleCallOut(schedule)),
            format!("ScheduleCallOut({diagnostic})")
        );
    }

    #[tokio::test]
    async fn pending_file_effects_change_only_their_recorded_paths() {
        use lpc_rs_core::lpc_path::LibRoot;

        use crate::interpreter::{
            file_view::{Seen, read_through},
            stm::TxnHandle,
        };

        let root = crate::test_support::TempLib::new("pending-effect-paths");
        std::fs::write(root.join("file"), "abcd").unwrap();
        std::fs::write(root.join("other"), "untouched").unwrap();
        std::fs::create_dir(root.join("dir")).unwrap();
        let lib = LibRoot::new(&*root);
        let file = lib.resolve("/file", "/").unwrap();
        let other = lib.resolve("/other", "/").unwrap();
        let cases = [
            (
                Effect::WriteFile {
                    path: file.clone(),
                    contents: "new".to_owned(),
                },
                file.clone(),
                Seen::File(b"new".to_vec()),
            ),
            (
                Effect::AppendFile {
                    path: file.clone(),
                    contents: "ef".to_owned(),
                },
                file.clone(),
                Seen::File(b"abcdef".to_vec()),
            ),
            (
                Effect::RemoveFile { path: file.clone() },
                file.clone(),
                Seen::Missing,
            ),
            (
                Effect::WriteBytes {
                    path: file.clone(),
                    start: 1,
                    contents: b"XY".to_vec(),
                },
                file.clone(),
                Seen::File(b"aXYd".to_vec()),
            ),
            (
                Effect::ReplaceChars {
                    path: file.clone(),
                    start: 1,
                    contents: "XY".to_owned(),
                },
                file.clone(),
                Seen::File(b"aXYd".to_vec()),
            ),
            (
                Effect::CreateDir {
                    path: lib.resolve("/new-dir", "/").unwrap(),
                },
                lib.resolve("/new-dir", "/").unwrap(),
                Seen::Dir,
            ),
            (
                Effect::RemoveDir {
                    path: lib.resolve("/dir", "/").unwrap(),
                },
                lib.resolve("/dir", "/").unwrap(),
                Seen::Missing,
            ),
        ];
        for (effect, target, expected) in cases {
            assert!(effect.affects_file(target.server()));
            assert!(!effect.affects_file(other.server()));
            let txn = TxnHandle::empty();
            txn.with(|t| t.record_effect(effect));
            assert_eq!(read_through(&txn, target.server()).await.unwrap(), expected);
            assert_eq!(
                read_through(&txn, other.server()).await.unwrap(),
                Seen::File(b"untouched".to_vec())
            );
        }

        let destination = lib.resolve("/moved", "/").unwrap();
        let effect = Effect::Rename {
            path: file.clone(),
            to: destination.clone(),
        };
        assert!(effect.affects_file(file.server()));
        assert!(effect.affects_file(destination.server()));
        assert!(!effect.affects_file(other.server()));
        let txn = TxnHandle::empty();
        txn.with(|t| t.record_effect(effect));
        assert_eq!(
            read_through(&txn, file.server()).await.unwrap(),
            Seen::Missing
        );
        assert_eq!(
            read_through(&txn, destination.server()).await.unwrap(),
            Seen::File(b"abcd".to_vec())
        );
        assert_eq!(
            read_through(&txn, other.server()).await.unwrap(),
            Seen::File(b"untouched".to_vec())
        );
        assert_eq!(std::fs::read(file.server()).unwrap(), b"abcd");
        assert!(root.join("dir").is_dir());
        assert!(!root.join("new-dir").exists());
        assert!(!destination.server().exists());
    }

    #[tokio::test]
    async fn only_the_current_system_object_can_schedule_call_outs() {
        use crate::{
            interpreter::object_space::ObjectSpace,
            util::process_builder::compile_process_from_code,
        };

        let gs = global_state();
        let path = gs.config.master_object.as_str();
        let (old, _) = compile_process_from_code(&gs.object_space, path, "", None, None)
            .await
            .unwrap();
        let (new, _) = compile_process_from_code(&gs.object_space, path, "", None, None)
            .await
            .unwrap();
        assert!(
            gs.object_space
                .is_system_key(&gs.object_space.process_key(&old))
        );
        ObjectSpace::insert_process_physical(&gs.object_space, old.clone());
        let schedule = |owner: &Arc<Process>, id| {
            Effect::ScheduleCallOut(CallOutSchedule {
                id,
                process: Arc::downgrade(owner),
                player: None,
                func_ref: 0.into(),
                delay: chrono::Duration::seconds(100),
                repeat: None,
            })
        };
        schedule(&old, 11).flush(&gs).await;
        gs.with_call_outs(|calls| {
            assert_eq!(calls.len(), 1);
            assert!(calls.get_by_id(11).is_some());
        });
        ObjectSpace::insert_process_physical(&gs.object_space, new.clone());
        schedule(&old, 12).flush(&gs).await;
        gs.with_call_outs(|calls| {
            assert_eq!(calls.len(), 1);
            assert!(calls.get_by_id(12).is_none());
        });
        schedule(&new, 13).flush(&gs).await;
        gs.with_call_outs(|calls| {
            assert_eq!(calls.len(), 2);
            assert!(calls.get_by_id(13).is_some());
        });
    }

    #[tokio::test]
    async fn call_out_scheduling_can_precede_the_owners_physical_insert() {
        use crate::interpreter::stm::{
            Transaction, TxnHandle, commit_changeset, start_txn, txn_insert_process,
        };
        use crate::util::process_builder::compile_process_from_code;

        let gs = global_state();
        let (owner, _) = compile_process_from_code(&gs.object_space, "/pending.c", "", None, None)
            .await
            .unwrap();
        let mut live = start_txn(&gs.committer_tx).await.unwrap();
        let txn = TxnHandle::new(Transaction::new(live.inner.clone()));
        txn_insert_process(&txn, &gs.object_space, &owner);
        let changeset = txn.with(|t| t.take_changeset());
        live.disarm();
        commit_changeset(&gs.committer_tx, changeset)
            .await
            .unwrap()
            .unwrap();
        assert!(gs.object_space.lookup("/pending").is_none());

        Effect::ScheduleCallOut(CallOutSchedule {
            id: 0,
            process: Arc::downgrade(&owner),
            player: None,
            func_ref: 0.into(),
            delay: chrono::Duration::seconds(100),
            repeat: None,
        })
        .flush(&gs)
        .await;
        flush_effects(&gs, txn.with(|t| t.take_effects())).await;
        gs.with_call_outs(|calls| assert_eq!(calls.len(), 1));
    }

    /// A recorded socket op must arrive on its own channel when the batch is
    /// flushed, and a second `Effect` recorded against a second channel must
    /// go to that second channel: the op travels with the channel it was
    /// recorded on, never with the flushed batch's owner.
    #[tokio::test]
    async fn flush_delivers_socket_ops_on_their_recorded_channels() {
        let (tx_a, mut rx_a) = tokio::sync::mpsc::unbounded_channel();
        let (tx_b, mut rx_b) = tokio::sync::mpsc::unbounded_channel();
        let op_a = ConnectionOp::SendMessage("a".to_string());
        let op_b = ConnectionOp::SendMessage("b".to_string());

        let log = vec![
            Effect::Socket {
                op: op_a.clone(),
                tx: tx_a,
            },
            Effect::Socket {
                op: op_b.clone(),
                tx: tx_b,
            },
        ];

        let global_state = global_state();
        flush_effects(&global_state, log).await;

        assert_eq!(rx_a.recv().await, Some(op_a));
        assert_eq!(rx_b.recv().await, Some(op_b));
    }

    #[tokio::test]
    async fn exec_points_the_connection_at_the_body_then_announces_it() {
        let (tx, mut rx) = tokio::sync::mpsc::unbounded_channel();
        let addr = "127.0.0.1:1".parse().unwrap();
        let connection = Arc::new(Connection::new(addr, tx));
        let body = Arc::new(Process::default());

        let global_state = global_state();
        Effect::Exec {
            new_process: body.clone(),
            connection: connection.clone(),
        }
        .flush(&global_state)
        .await;

        assert!(Arc::ptr_eq(&connection.body().unwrap(), &body));
        assert_eq!(rx.recv().await, Some(ConnectionOp::Attached));
    }

    #[tokio::test]
    async fn append_file_creates_then_appends() {
        let root = crate::test_support::TempLib::new("append-effect");
        let server = root.join("out.txt");
        let gs = global_state();
        for contents in ["one\n", "two\n"] {
            Effect::AppendFile {
                path: lpc_rs_core::lpc_path::LibRoot::new(&*root)
                    .resolve("/out.txt", "/")
                    .unwrap(),
                contents: contents.to_owned(),
            }
            .flush(&gs)
            .await;
        }
        assert_eq!(std::fs::read_to_string(&server).unwrap(), "one\ntwo\n");
    }

    #[tokio::test]
    async fn replacement_skips_name_collisions_and_leaves_existing_entries_intact() {
        let root = crate::test_support::TempLib::new("replacement-name-collision");
        let destination = root.join("save");
        let occupied = root.join("save.0.tmp");
        std::fs::write(&occupied, "existing data").unwrap();
        let (path, _) = create_replacement(&destination, None, &AtomicU64::new(0))
            .await
            .unwrap();
        assert_eq!(path, root.join("save.1.tmp"));
        assert_eq!(std::fs::read_to_string(occupied).unwrap(), "existing data");
    }

    #[tokio::test]
    async fn replacement_retries_only_collisions_and_stops_when_names_are_exhausted() {
        let root = crate::test_support::TempLib::new("replacement-failures");
        let sequence = AtomicU64::new(0);
        let error = create_replacement(&root.join("missing/save"), None, &sequence)
            .await
            .unwrap_err();
        assert_eq!(error.kind(), std::io::ErrorKind::NotFound);
        assert_eq!(sequence.load(Ordering::Relaxed), 1);

        for n in 0..32 {
            std::fs::write(root.join(format!("save.{n}.tmp")), "").unwrap();
        }
        let sequence = AtomicU64::new(0);
        let error = create_replacement(&root.join("save"), None, &sequence)
            .await
            .unwrap_err();
        assert_eq!(error.kind(), std::io::ErrorKind::AlreadyExists);
        assert_eq!(sequence.load(Ordering::Relaxed), 32);
    }

    #[cfg(unix)]
    #[tokio::test]
    async fn replacement_for_an_existing_file_starts_with_no_permission_bits() {
        use std::os::unix::fs::PermissionsExt;

        let root = crate::test_support::TempLib::new("replacement-private-file");
        let permissions = std::fs::Permissions::from_mode(0o400);
        let (_, file) =
            create_replacement(&root.join("save"), Some(&permissions), &AtomicU64::new(0))
                .await
                .unwrap();
        assert_eq!(
            file.metadata().await.unwrap().permissions().mode() & 0o777,
            0
        );
    }

    #[tokio::test]
    async fn write_file_replaces_the_whole_file_and_leaves_no_temp() {
        let root = crate::test_support::TempLib::new("write-file-effect");
        let server = root.join("save.o");
        std::fs::write(&server, "old contents that are longer\n").unwrap();
        let gs = global_state();
        Effect::WriteFile {
            path: lpc_rs_core::lpc_path::LibRoot::new(&*root)
                .resolve("/save.o", "/")
                .unwrap(),
            contents: "a 1\n".to_owned(),
        }
        .flush(&gs)
        .await;
        assert_eq!(std::fs::read_to_string(&server).unwrap(), "a 1\n");
        let entries: Vec<_> = std::fs::read_dir(&*root)
            .unwrap()
            .map(|e| e.unwrap().file_name().to_string_lossy().into_owned())
            .collect();
        assert!(!entries.iter().any(|f| f.ends_with(".tmp")), "{entries:?}");
    }

    #[tokio::test]
    async fn write_file_creates_a_missing_file() {
        let root = crate::test_support::TempLib::new("write-file-effect-new");
        let server = root.join("new.o");
        Effect::WriteFile {
            path: lpc_rs_core::lpc_path::LibRoot::new(&*root)
                .resolve("/new.o", "/")
                .unwrap(),
            contents: "b 2\n".to_owned(),
        }
        .flush(&global_state())
        .await;
        assert_eq!(std::fs::read_to_string(&server).unwrap(), "b 2\n");
    }

    #[tokio::test]
    async fn failed_replacement_preserves_the_target_and_cleans_up_the_temporary_file() {
        let root = crate::test_support::TempLib::new("write-file-effect-failure");
        let server = root.join("target");
        std::fs::create_dir(&server).unwrap();
        std::fs::write(server.join("original.txt"), "original").unwrap();
        Effect::WriteFile {
            path: lpc_rs_core::lpc_path::LibRoot::new(&*root)
                .resolve("/target", "/")
                .unwrap(),
            contents: "replacement".to_owned(),
        }
        .flush(&global_state())
        .await;
        assert_eq!(
            std::fs::read_to_string(server.join("original.txt")).unwrap(),
            "original"
        );
        let entries: Vec<_> = std::fs::read_dir(&*root)
            .unwrap()
            .map(|entry| entry.unwrap().file_name().to_string_lossy().into_owned())
            .collect();
        assert_eq!(entries, ["target"]);
    }

    #[tokio::test]
    async fn remove_file_unlinks() {
        let root = crate::test_support::TempLib::new("remove-effect");
        let server = root.join("gone.txt");
        std::fs::write(&server, "x").unwrap();
        Effect::RemoveFile {
            path: lpc_rs_core::lpc_path::LibRoot::new(&*root)
                .resolve("/gone.txt", "/")
                .unwrap(),
        }
        .flush(&global_state())
        .await;
        assert!(!server.exists());
    }

    /// A commit-time failure has no caller to error into; it goes to the
    /// debug log, naming the in-game path.
    #[tokio::test]
    async fn a_failed_file_effect_is_logged_not_raised() {
        use lpc_rs_utils::{config::ConfigBuilder, debug_log::DebugLog};
        use tokio::io::AsyncReadExt;

        let root = crate::test_support::TempLib::new("failed-effect");
        let (writer, mut reader) = tokio::io::duplex(1024);
        let config = ConfigBuilder::default()
            .lib_dir("./tests/fixtures/code")
            .debug_log(DebugLog::new(writer))
            .build()
            .unwrap();
        let (vm_tx, _vm_rx) = tokio::sync::mpsc::channel(16);
        let gs = GlobalState::new(config, vm_tx);
        Effect::RemoveFile {
            path: lpc_rs_core::lpc_path::LibRoot::new(&*root)
                .resolve("/missing.txt", "/")
                .unwrap(),
        }
        .flush(&gs)
        .await;
        let mut buf = vec![0u8; 256];
        let n = tokio::time::timeout(std::time::Duration::from_secs(1), reader.read(&mut buf))
            .await
            .expect("the log line arrives")
            .unwrap();
        let logged = String::from_utf8_lossy(&buf[..n]);
        assert!(logged.starts_with("rm: /missing.txt:"), "{logged}");
    }
}
