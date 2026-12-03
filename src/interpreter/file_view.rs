//! A file as the calling task will leave it: the disk, with the task's own
//! pending effects on that path applied in order, so a read sees what an
//! earlier write in the same task will commit.

use std::{
    io::{Error, ErrorKind},
    path::Path,
};

use async_trait::async_trait;
use tokio::io::AsyncReadExt;

use crate::{
    compiler::source_reader::{DiskSourceReader, SourceKind, SourceReader},
    interpreter::stm::{PendingFileOp, TxnHandle},
};

mod directory;
mod entry;
mod metadata;
mod range;

pub(crate) use directory::{PendingDirectoryView, directory_is_empty};
pub(crate) use entry::{EntryKind, PendingEntryView, entry_kind};
pub(crate) use metadata::{FileMetadata, metadata_through};
pub(crate) use range::read_disk_range;

/// Compiler inputs include the loading attempt's pending file changes.
#[derive(Debug)]
pub(crate) struct TransactionSourceReader(pub(crate) TxnHandle);

#[async_trait]
impl SourceReader for TransactionSourceReader {
    async fn read(&self, path: &Path) -> std::io::Result<Vec<u8>> {
        let seen = read_source(&DiskSourceReader, path).await?;
        merge_pending(&self.0, path, seen).await?.into_bytes()
    }

    async fn kind(&self, path: &Path) -> std::io::Result<SourceKind> {
        if !self.0.with(|t| t.has_pending_file_ops(path)) {
            return DiskSourceReader.kind(path).await;
        }
        match read_through(&self.0, path).await? {
            Seen::File(_) => Ok(SourceKind::File),
            Seen::Dir => Ok(SourceKind::Directory),
            Seen::Missing => Err(Error::from(ErrorKind::NotFound)),
        }
    }
}

async fn read_source(reader: &impl SourceReader, path: &Path) -> std::io::Result<Seen> {
    // Classify read failures instead of probing every successful source read.
    Ok(match reader.read(path).await {
        Ok(bytes) => Seen::File(bytes),
        Err(e) if e.kind() == ErrorKind::NotFound => Seen::Missing,
        Err(e) if e.kind() == ErrorKind::IsADirectory => Seen::Dir,
        Err(e) => {
            if reader.kind(path).await.ok() == Some(SourceKind::Directory) {
                Seen::Dir
            } else {
                return Err(e);
            }
        }
    })
}

/// What is at a path.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum Seen {
    Missing,
    Dir,
    File(Vec<u8>),
}

impl Seen {
    /// The file's bytes, or the I/O error a read of a missing path or a
    /// directory raises.
    pub(crate) fn into_bytes(self) -> std::io::Result<Vec<u8>> {
        match self {
            Seen::File(bytes) => Ok(bytes),
            Seen::Missing => Err(Error::new(
                ErrorKind::NotFound,
                "No such file or directory (os error 2)",
            )),
            Seen::Dir => Err(Error::new(
                ErrorKind::IsADirectory,
                "Is a directory (os error 21)",
            )),
        }
    }
}

/// What is on disk at `server`.
async fn on_disk(server: &Path) -> std::io::Result<Seen> {
    match tokio::fs::metadata(server).await {
        Ok(m) if m.is_dir() => Ok(Seen::Dir),
        Ok(_) => Ok(Seen::File(tokio::fs::read(server).await?)),
        Err(e) if e.kind() == ErrorKind::NotFound => Ok(Seen::Missing),
        Err(e) => Err(e),
    }
}

/// `server` as this task will leave it: the disk with the task's
/// pending changes to the path applied. A rename's source is read as it is
/// on disk.
pub(crate) async fn read_through(txn: &TxnHandle, server: &Path) -> std::io::Result<Seen> {
    merge_pending(txn, server, on_disk(server).await?).await
}

async fn merge_pending(txn: &TxnHandle, server: &Path, seen: Seen) -> std::io::Result<Seen> {
    apply_pending(txn.with(|t| t.pending_file_ops(server)), seen, None).await
}

pub(crate) async fn read_through_bounded(
    txn: &TxnHandle,
    server: &Path,
    limit: usize,
) -> std::io::Result<Seen> {
    let (reset, ops) = txn.with(|t| t.bounded_file_ops(server, limit))?;
    let initial = if reset {
        Seen::Missing
    } else {
        on_disk_bounded(server, limit).await?
    };
    apply_pending(ops, initial, Some(limit)).await
}

pub(crate) async fn on_disk_bounded(server: &Path, limit: usize) -> std::io::Result<Seen> {
    let metadata = match tokio::fs::symlink_metadata(server).await {
        Ok(metadata) => metadata,
        Err(error) if error.kind() == ErrorKind::NotFound => return Ok(Seen::Missing),
        Err(error) => return Err(error),
    };
    if metadata.is_dir() {
        return Ok(Seen::Dir);
    }
    if !metadata.is_file() || metadata.len() > limit as u64 {
        return Err(Error::other(
            "editor requires a regular text file of at most 1 MiB",
        ));
    }
    let mut bytes = Vec::new();
    tokio::fs::File::open(server)
        .await?
        .take(limit.saturating_add(1) as u64)
        .read_to_end(&mut bytes)
        .await?;
    check_limit(Some(limit), bytes.len())?;
    Ok(Seen::File(bytes))
}

fn check_limit(limit: Option<usize>, length: usize) -> std::io::Result<()> {
    if limit.is_some_and(|limit| length > limit) {
        return Err(Error::other("editor file exceeds 1 MiB"));
    }
    Ok(())
}

async fn apply_pending(
    ops: Vec<PendingFileOp>,
    mut seen: Seen,
    limit: Option<usize>,
) -> std::io::Result<Seen> {
    for op in ops {
        seen = match op {
            PendingFileOp::Replace(contents) => Seen::File(contents.into_bytes()),
            PendingFileOp::Append(contents) => {
                let mut bytes = match seen {
                    Seen::File(bytes) => bytes,
                    _ => Vec::new(),
                };
                check_limit(limit, bytes.len().saturating_add(contents.len()))?;
                bytes.extend_from_slice(contents.as_bytes());
                Seen::File(bytes)
            }
            PendingFileOp::Remove | PendingFileOp::RemoveDir => Seen::Missing,
            PendingFileOp::MakeDir => Seen::Dir,
            PendingFileOp::CopyOf(from) => match limit {
                Some(limit) => on_disk_bounded(from.server(), limit).await?,
                None => on_disk(from.server()).await?,
            },
            PendingFileOp::WriteBytes { start, contents } => match seen {
                Seen::File(mut bytes) => {
                    let start = usize::try_from(start).unwrap_or(usize::MAX);
                    let end = start.saturating_add(contents.len());
                    check_limit(limit, end)?;
                    if bytes.len() < end {
                        bytes.resize(end, 0);
                    }
                    bytes[start..end].copy_from_slice(&contents);
                    Seen::File(bytes)
                }
                other => other,
            },
            PendingFileOp::ReplaceChars { start, contents } => match seen {
                Seen::File(bytes) => match String::from_utf8(bytes) {
                    Ok(text) => {
                        let mut out = String::with_capacity(text.len() + contents.len());
                        let mut chars = text.chars();
                        out.extend(chars.by_ref().take(start));
                        out.push_str(&contents);
                        out.extend(chars.skip(contents.chars().count()));
                        check_limit(limit, out.len())?;
                        Seen::File(out.into_bytes())
                    }
                    Err(e) => Seen::File(e.into_bytes()),
                },
                other => other,
            },
        };
    }
    Ok(seen)
}

#[cfg(test)]
mod tests {
    use std::sync::Arc;

    use indoc::indoc;
    use lpc_rs_core::lpc_path::LibRoot;

    use super::*;

    use crate::{
        interpreter::{
            lpc_ref::LpcRef,
            stm::Effect,
            vm::{Vm, global_state::GlobalState},
        },
        test_support::{PERMISSIVE_MASTER, TempLib, temp_lib_config},
    };

    #[tokio::test]
    async fn bounded_disk_reads_accept_the_exact_limit_and_preserve_lookup_errors() {
        let root = TempLib::new("bounded-file-exact-limit");
        let file = root.join("file");
        std::fs::write(&file, b"four").unwrap();
        assert_eq!(
            on_disk_bounded(&file, 4).await.unwrap(),
            Seen::File(b"four".to_vec())
        );
        assert!(on_disk_bounded(&file, 3).await.is_err());
        assert_eq!(
            on_disk_bounded(&file.join("child"), 4)
                .await
                .unwrap_err()
                .kind(),
            ErrorKind::NotADirectory,
        );
    }

    #[cfg(unix)]
    #[tokio::test]
    async fn bounded_disk_reads_refuse_a_symlink_even_when_its_target_fits() {
        let root = TempLib::new("bounded-file-symlink");
        std::fs::write(root.join("file"), b"four").unwrap();
        std::os::unix::fs::symlink("file", root.join("alias")).unwrap();
        assert!(on_disk_bounded(&root.join("alias"), 4).await.is_err());
    }

    #[tokio::test]
    async fn bounded_file_views_check_pending_payload_size_before_replay() {
        let root = TempLib::new("bounded-file-pending-budget");
        let path = LibRoot::new(&*root).resolve("/file", "/").unwrap();
        std::fs::write(path.server(), b"data").unwrap();

        let txn = TxnHandle::empty();
        txn.with(|txn| {
            txn.record_effect(Effect::WriteFile {
                path: path.clone(),
                contents: "larger".into(),
            })
        });
        assert!(read_through_bounded(&txn, path.server(), 4).await.is_err());

        let txn = TxnHandle::empty();
        txn.with(|txn| {
            for contents in [b"abc".to_vec(), b"xyz".to_vec()] {
                txn.record_effect(Effect::WriteBytes {
                    path: path.clone(),
                    start: 0,
                    contents,
                });
            }
        });
        assert!(read_through_bounded(&txn, path.server(), 4).await.is_err());
    }

    #[cfg(unix)]
    #[tokio::test]
    async fn bounded_editor_views_skip_superseded_disk_and_limit_needed_sources() {
        let root = TempLib::new("bounded-editor-file-view");
        std::os::unix::fs::symlink("file", root.join("file")).unwrap();
        let path = LibRoot::new(&*root).resolve("/file", "/").unwrap();
        let txn = TxnHandle::empty();
        txn.with(|txn| {
            txn.record_effect(Effect::WriteFile {
                path: path.clone(),
                contents: "text".into(),
            })
        });
        assert_eq!(
            read_through_bounded(&txn, path.server(), 8).await.unwrap(),
            Seen::File(b"text".to_vec())
        );

        let source = LibRoot::new(&*root).resolve("/source", "/").unwrap();
        std::fs::File::create(source.server())
            .unwrap()
            .set_len(1024 * 1024 * 16)
            .unwrap();
        txn.with(|txn| {
            txn.record_effect(Effect::Rename {
                path: source,
                to: path.clone(),
            })
        });
        assert!(read_through_bounded(&txn, path.server(), 8).await.is_err());

        txn.with(|txn| {
            txn.record_effect(Effect::WriteFile {
                path: path.clone(),
                contents: "ok".into(),
            });
            txn.record_effect(Effect::WriteBytes {
                path: path.clone(),
                start: 1024 * 1024 * 16,
                contents: vec![0],
            });
        });
        assert!(read_through_bounded(&txn, path.server(), 8).await.is_err());
    }

    #[derive(Debug)]
    struct SourceResult {
        read_error: Option<ErrorKind>,
        kind: Option<SourceKind>,
    }

    #[async_trait]
    impl SourceReader for SourceResult {
        async fn read(&self, _: &Path) -> std::io::Result<Vec<u8>> {
            match self.read_error {
                Some(kind) => Err(kind.into()),
                None => Ok(vec![1, 2, 3]),
            }
        }

        async fn kind(&self, _: &Path) -> std::io::Result<SourceKind> {
            self.kind.ok_or_else(|| ErrorKind::NotFound.into())
        }
    }

    #[tokio::test]
    async fn source_reads_preserve_errors_and_recognize_directories() {
        for (read_error, kind, expected) in [
            (None, None, Ok(Seen::File(vec![1, 2, 3]))),
            (Some(ErrorKind::NotFound), None, Ok(Seen::Missing)),
            (Some(ErrorKind::IsADirectory), None, Ok(Seen::Dir)),
            (
                Some(ErrorKind::PermissionDenied),
                Some(SourceKind::Directory),
                Ok(Seen::Dir),
            ),
            (
                Some(ErrorKind::PermissionDenied),
                Some(SourceKind::File),
                Err(ErrorKind::PermissionDenied),
            ),
            (
                Some(ErrorKind::PermissionDenied),
                Some(SourceKind::Other),
                Err(ErrorKind::PermissionDenied),
            ),
            (
                Some(ErrorKind::PermissionDenied),
                None,
                Err(ErrorKind::PermissionDenied),
            ),
        ] {
            let reader = SourceResult { read_error, kind };
            assert_eq!(
                read_source(&reader, Path::new("/source"))
                    .await
                    .map_err(|error| error.kind()),
                expected,
                "{reader:?}",
            );
        }
    }

    #[tokio::test]
    async fn reads_without_pending_effects_preserve_disk_entry_kinds() {
        let root = TempLib::new("file-view-entry-kinds");
        std::fs::write(root.join("file"), "abc").unwrap();
        std::fs::create_dir(root.join("directory")).unwrap();
        let txn = TxnHandle::empty();
        for (name, expected) in [
            ("file", Seen::File(b"abc".to_vec())),
            ("directory", Seen::Dir),
            ("missing", Seen::Missing),
        ] {
            assert_eq!(
                read_through(&txn, &root.join(name)).await.unwrap(),
                expected
            );
        }
    }

    #[cfg(unix)]
    #[tokio::test]
    async fn a_file_used_as_a_parent_preserves_the_metadata_error() {
        let root = TempLib::new("file-view-invalid-parent");
        std::fs::write(root.join("file"), "abc").unwrap();
        let error = read_through(&TxnHandle::empty(), &root.join("file/child"))
            .await
            .unwrap_err();
        assert_eq!(error.kind(), ErrorKind::NotADirectory);
    }

    #[tokio::test]
    async fn pending_byte_writes_overwrite_and_extend_without_changing_disk() {
        let root = TempLib::new("file-view-byte-writes");
        std::fs::write(root.join("file"), "abc").unwrap();
        let path = LibRoot::new(&*root).resolve("/file", "/").unwrap();
        for (start, contents, expected) in [(1, "Z", "aZc"), (3, "!", "abc!"), (1, "XY", "aXY")] {
            let txn = TxnHandle::empty();
            txn.with(|t| {
                t.record_effect(Effect::WriteBytes {
                    path: path.clone(),
                    start,
                    contents: contents.as_bytes().to_vec(),
                });
            });
            assert_eq!(
                read_through(&txn, path.server()).await.unwrap(),
                Seen::File(expected.as_bytes().to_vec()),
            );
            assert_eq!(std::fs::read(path.server()).unwrap(), b"abc");
        }
    }

    async fn allowing_vm(root: &TempLib) -> Vm {
        let config = lpc_rs_utils::config::ConfigBuilder::default()
            .lib_dir(root.to_str().unwrap())
            .system_include_dirs(vec!["/include"])
            .build()
            .unwrap();
        let vm = Vm::new(config);
        vm.create_process_from_code(
            "/secure/master.c",
            format!("{PERMISSIVE_MASTER}\nint valid_write() {{ return 1; }}"),
        )
        .await
        .unwrap();
        vm
    }

    async fn header_editing_vm(root: &TempLib, edit: &str) -> Vm {
        std::fs::write(root.join("value.h"), "#define VALUE 1\n").unwrap();
        std::fs::write(
            root.join("child.c"),
            "#include \"value.h\"\nint value() { return VALUE; }",
        )
        .unwrap();
        let vm = Vm::new(temp_lib_config(root));
        vm.create_process_from_code(
            "/secure/master.c",
            format!(
                r#"
                int valid_load(string path, string func, object caller, string program) {{ return 1; }}
                int valid_write() {{ return 1; }}
                int valid_read(string path, string func, object caller, string program) {{
                    if (func == "include" && path == "/value.h") {{ {edit} }}
                    return func == "include";
                }}
                "#,
            ),
        )
        .await
        .unwrap();
        vm
    }

    #[tokio::test]
    async fn include_reads_see_header_writes_by_the_permission_apply() {
        let root = TempLib::new("compile-header-permission-write");
        let vm = header_editing_vm(
            &root,
            r##"rm(path); write_file(path, "#define VALUE 42\n");"##,
        )
        .await;
        let task = vm
            .initialize_process_from_code(
                "/caller.c",
                "int create() { return \"/child\"->value(); }",
            )
            .await
            .unwrap();
        assert_eq!(task.result(), Some(LpcRef::from(42)));
    }

    #[tokio::test]
    async fn include_reads_see_directories_created_by_the_permission_apply() {
        let root = TempLib::new("compile-header-permission-directory");
        let vm = header_editing_vm(&root, "mkdir(path);").await;
        std::fs::remove_file(root.join("value.h")).unwrap();
        let error = vm
            .initialize_process_from_code(
                "/caller.c",
                "int create() { return \"/child\"->value(); }",
            )
            .await
            .unwrap_err();
        assert!(
            error
                .to_string()
                .contains("attempt to include a directory: `/value.h`"),
            "{error}"
        );
    }

    #[tokio::test]
    async fn loading_sees_new_source_headers_and_inherited_files() {
        let root = TempLib::new("compile-pending-inputs");
        let vm = allowing_vm(&root).await;
        let task = vm.initialize_process_from_code("/caller.c", indoc! {r##"
            int create() {
                mkdir("/work");
                mkdir("/include");
                write_file("/include/value.h", "#define VALUE 40\n");
                write_file("/work/local.h", "#define EXTRA 2\n");
                write_file("/work/parent.c", "#include <value.h>\nint value() { return VALUE; }");
                write_file("/work/child.c", "#include \"local.h\"\ninherit \"parent\"; int answer() { return value() + EXTRA; }");
                return "/work/child"->answer();
            }
        "##}).await.unwrap();
        assert_eq!(task.result(), Some(LpcRef::from(42)));
        assert!(root.join("work/child.c").is_file());
        assert!(vm.global_state.object_space.lookup("/work/child").is_some());
    }

    #[tokio::test]
    async fn replacing_source_reloads_the_new_snippet_in_the_same_attempt() {
        let root = TempLib::new("compile-replace-source");
        std::fs::write(root.join("scratch.c"), "int value() { return 1; }").unwrap();
        let vm = allowing_vm(&root).await;
        let task = vm
            .initialize_process_from_code(
                "/caller.c",
                indoc! {r##"
            int create() {
                object old = load_object("/scratch");
                int before = old->value();
                destruct(old);
                rm("/scratch.c");
                write_file("/scratch.c", "int value() { return 2; }");
                object fresh = load_object("/scratch");
                return before * 10 + fresh->value();
            }
        "##},
            )
            .await
            .unwrap();
        assert_eq!(task.result(), Some(LpcRef::from(12)));
    }

    #[tokio::test]
    async fn removed_sources_and_headers_are_absent_during_compilation() {
        let root = TempLib::new("compile-removed-inputs");
        std::fs::create_dir(root.join("include")).unwrap();
        std::fs::write(root.join("value.h"), "#define VALUE 1\n").unwrap();
        std::fs::write(root.join("include/value.h"), "#define VALUE 2\n").unwrap();
        std::fs::write(root.join("gone.c"), "").unwrap();
        let vm = allowing_vm(&root).await;
        let task = vm
            .initialize_process_from_code(
                "/caller.c",
                indoc! {r##"
            int create() {
                rm("/gone.c");
                rm("/value.h");
                write_file("/scratch.c", "#include \"value.h\"\nint value() { return VALUE; }");
                return !load_object("/gone") && "/scratch"->value() == 2;
            }
        "##},
            )
            .await
            .unwrap();
        assert_eq!(task.result(), Some(LpcRef::from(1)));
    }

    #[tokio::test]
    async fn an_aborted_load_publishes_neither_source_nor_object() {
        let root = TempLib::new("compile-pending-abort");
        let vm = allowing_vm(&root).await;
        let error = vm
            .initialize_process_from_code(
                "/caller.c",
                indoc! {r##"
            void create() {
                write_file("/scratch.c", "int value() { return 42; }");
                if ("/scratch"->value() != 42) throw("wrong value");
                throw("abort after execution");
            }
        "##},
            )
            .await
            .unwrap_err();
        assert!(
            error.to_string().contains("abort after execution"),
            "{error}"
        );
        assert!(!root.join("scratch.c").exists());
        assert!(vm.global_state.object_space.lookup("/scratch").is_none());
    }

    #[tokio::test]
    async fn rejected_attempts_recompile_without_duplicate_file_effects() {
        let root = TempLib::new("compile-pending-retry");
        let (tx, _rx) = tokio::sync::mpsc::channel(16);
        let state = Arc::new(GlobalState::new_rejecting(
            Arc::new(temp_lib_config(&root)),
            tx,
            3,
        ));
        state
            .object_space
            .create_process_from_code(
                "/secure/master.c",
                format!("{PERMISSIVE_MASTER}\nint valid_write() {{ return 1; }}"),
            )
            .await
            .unwrap();
        let task = state
            .initialize_process_from_code(
                "/caller.c",
                indoc! {r##"
            int create() {
                write_file("/scratch.c", "int value() { return 42; }");
                return "/scratch"->value();
            }
        "##},
            )
            .await
            .unwrap();
        assert_eq!(task.result(), Some(LpcRef::from(42)));
        assert_eq!(state.attempt_telemetry().conflicts, 3);
        assert_eq!(
            std::fs::read_to_string(root.join("scratch.c")).unwrap(),
            "int value() { return 42; }"
        );
        assert!(state.object_space.lookup("/scratch").is_some());
    }
}
