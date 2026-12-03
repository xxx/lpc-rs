use lpc_rs_errors::Result;

use crate::interpreter::{
    editor::{self, Authority, Editor},
    efun::efun_context::EfunContext,
    lpc_ref::LpcRef,
    stm::Effect,
};
use crate::telnet::ops::ConnectionOp;

fn authority<const N: usize>(context: &EfunContext<'_, N>) -> Authority {
    Authority::new(
        context.process(),
        context.calling_program(),
        context.in_game_cwd(),
    )
}

fn path<'a, const N: usize>(context: &'a EfunContext<'_, N>, operation: &str) -> Result<&'a str> {
    if context.arg_count() == 0 {
        return Ok("");
    }
    context
        .arg(0)
        .as_str()
        .ok_or_else(|| context.runtime_error(format!("{operation}: path must be a string")))
}

pub(super) async fn ed<const N: usize>(context: &mut EfunContext<'_, N>) -> Result<()> {
    let path = path(context, "ed")?;
    let owner = context
        .this_player()
        .load_full()
        .ok_or_else(|| context.runtime_error("ed: no interactive player"))?;
    let connection = context
        .txn()
        .with(|txn| txn.read_connection(owner.connection.id))
        .ok_or_else(|| context.runtime_error("ed: no interactive player"))?;
    let message = editor::start(
        context.task_context(),
        Some(context.chain()),
        &owner,
        authority(context),
        path,
        false,
        Some(&connection),
    )
    .await?;
    context.record_effect(Effect::Socket {
        op: ConnectionOp::EditorOpen(message),
        tx: connection.sender(),
    });
    Ok(())
}

pub(super) async fn ed_start<const N: usize>(context: &mut EfunContext<'_, N>) -> Result<()> {
    let path = path(context, "ed_start")?;
    let restricted = if context.arg_count() > 1 {
        let LpcRef::Int(restricted) = context.arg(1) else {
            return Err(context.runtime_error("ed_start: restricted must be an integer"));
        };
        restricted.0 != 0
    } else {
        false
    };
    let message = editor::start(
        context.task_context(),
        Some(context.chain()),
        context.process(),
        authority(context),
        path,
        restricted,
        None,
    )
    .await?;
    context.return_efun_result(LpcRef::from(message));
    Ok(())
}

pub(super) async fn ed_cmd<const N: usize>(context: &mut EfunContext<'_, N>) -> Result<()> {
    let command = context
        .arg(0)
        .as_str()
        .ok_or_else(|| context.runtime_error("ed_cmd: command must be a string"))?;
    let editor = Editor::read(context.txn(), context.process())
        .filter(|editor| editor.prompt().is_none())
        .ok_or_else(|| context.runtime_error("ed_cmd: no LPC-driven editor is active"))?;
    let output = editor::command(
        context.task_context(),
        Some(context.chain()),
        context.process(),
        &authority(context),
        editor,
        command,
    )
    .await?;
    context.return_efun_result(LpcRef::from(output));
    Ok(())
}

pub(super) fn query_ed_mode<const N: usize>(context: &mut EfunContext<'_, N>) -> Result<()> {
    let mode =
        Editor::read(context.txn(), context.process()).map_or(-1, |editor| editor.mode() as i64);
    context.return_efun_result(LpcRef::from(mode));
    Ok(())
}

#[cfg(test)]
mod tests {
    use std::sync::Arc;

    use crate::{
        command::command_task::{CommandTask, run_command_line},
        interpreter::{
            lpc_ref::LpcRef,
            process::Process,
            stm::{AttemptBody, Conflict},
            task::{apply_function::apply_function_by_name, task_template::TaskTemplate},
            vm::Vm,
        },
        telnet::ops::ConnectionOp,
        test_support::{TempLib, connect, temp_lib_config},
    };

    const SCRIPT: &str = r#"
        string open_file(string filename, int restricted) { return ed_start(filename, restricted); }
        string unnamed() { return ed_start(); }
        string line(string command) { return ed_cmd(command); }
        int mode() { return query_ed_mode(); }
        void abort_edit() {
            ed_cmd("a");
            ed_cmd("discard me");
            ed_cmd(".");
            ed_cmd("wq");
            throw("aborted edit");
        }
    "#;

    async fn setup(root: &TempLib) -> Vm {
        let vm = Vm::new(temp_lib_config(root));
        vm.initialize_process_from_code(
            "/secure/master.c",
            r#"
            int valid_read(string path, string operation, object caller, string program) {
                return path != "/secret.txt";
            }
            int valid_write(string path, string operation, object caller, string program) {
                return path != "/denied.txt";
            }
        "#,
        )
        .await
        .unwrap();
        vm
    }

    async fn object(vm: &Vm, name: &str, code: &str) -> Arc<Process> {
        vm.initialize_process_from_code(name, code)
            .await
            .unwrap()
            .context
            .process
    }

    async fn call(
        vm: &Vm,
        object: &Arc<Process>,
        function: &str,
        args: &[LpcRef],
    ) -> lpc_rs_errors::Result<LpcRef> {
        let template = TaskTemplate::from(vm.global_state.clone());
        template.set_this_player(Some(object.clone()));
        apply_function_by_name(function, args, object.clone(), template, Some(5_000))
            .await
            .expect("test function is present")
    }

    async fn line(vm: &Vm, object: &Arc<Process>, command: &str) -> String {
        let value = call(vm, object, "line", &[command.into()]).await.unwrap();
        value.as_str().unwrap().to_owned()
    }

    #[tokio::test]
    async fn native_editor_rolls_back_an_aborted_edit_and_saves_utf8() {
        let root = TempLib::new("native-editor");
        std::fs::write(root.join("notes"), "first\ncafé").unwrap();
        let vm = setup(&root).await;
        let editor = object(&vm, "/writer.c", SCRIPT).await;
        let other = object(&vm, "/other.c", SCRIPT).await;
        call(&vm, &editor, "open_file", &["notes".into(), 0.into()])
            .await
            .unwrap();
        call(&vm, &other, "unnamed", &[]).await.unwrap();
        assert!(
            call(&vm, &editor, "abort_edit", &[])
                .await
                .unwrap_err()
                .to_string()
                .contains("aborted edit")
        );
        assert_eq!(
            std::fs::read_to_string(root.join("notes")).unwrap(),
            "first\ncafé"
        );
        assert_eq!(line(&vm, &editor, "%p").await, "first\ncafé\n");
        assert_eq!(line(&vm, &editor, "2s/café/猫/").await, "");
        assert_eq!(line(&vm, &editor, "a").await, "");
        assert_eq!(
            call(&vm, &editor, "mode", &[]).await.unwrap(),
            LpcRef::from(3)
        );
        line(&vm, &editor, "").await;
        line(&vm, &editor, ".").await;

        assert_eq!(line(&vm, &editor, "wq").await, "Save staged.\n");
        assert_eq!(
            call(&vm, &editor, "mode", &[]).await.unwrap(),
            LpcRef::from(-1)
        );
        assert_eq!(
            std::fs::read_to_string(root.join("notes")).unwrap(),
            "first\n猫\n\n"
        );
        assert_eq!(line(&vm, &other, "f").await, "[No file]\n");
    }

    #[tokio::test]
    async fn rejected_and_failed_saves_keep_the_draft() {
        let root = TempLib::new("editor-save-failure");
        std::fs::write(root.join("notes"), "original\n").unwrap();
        let vm = setup(&root).await;
        let editor = object(&vm, "/writer.c", SCRIPT).await;
        let other = object(&vm, "/other.c", SCRIPT).await;
        let denied = call(&vm, &editor, "open_file", &["/secret.txt".into(), 0.into()])
            .await
            .unwrap_err();
        assert!(denied.to_string().contains("permission denied"));
        for owner in [&editor, &other] {
            call(&vm, owner, "open_file", &["notes".into(), 0.into()])
                .await
                .unwrap();
        }
        line(&vm, &editor, "s/original/updated/").await;
        line(&vm, &editor, "wq").await;
        line(&vm, &other, "s/original/my draft/").await;
        let denied = call(&vm, &other, "line", &["wq /denied.txt".into()])
            .await
            .unwrap_err();
        assert!(denied.to_string().contains("permission denied"));
        line(&vm, &other, "wq").await;
        assert_eq!(
            line(&vm, &other, "%p").await,
            "/notes: save failed: file changed or already exists\nmy draft\n"
        );
        assert_eq!(
            std::fs::read_to_string(root.join("notes")).unwrap(),
            "updated\n"
        );

        line(&vm, &other, "wq /missing/notes").await;
        let view = line(&vm, &other, "%p").await;
        assert!(view.starts_with("/missing/notes: save failed:"), "{view}");
        assert!(view.ends_with("my draft\n"), "{view}");
        line(&vm, &other, "wq /recovery").await;
        assert_eq!(
            std::fs::read_to_string(root.join("recovery")).unwrap(),
            "my draft\n"
        );
    }

    #[tokio::test]
    async fn restricted_editing_saves_only_the_original_path() {
        let root = TempLib::new("editor-restricted");
        let vm = setup(&root).await;
        let editor = object(&vm, "/writer.c", SCRIPT).await;
        call(&vm, &editor, "open_file", &["notes".into(), 1.into()])
            .await
            .unwrap();
        line(&vm, &editor, "a").await;
        line(&vm, &editor, "text").await;
        line(&vm, &editor, ".").await;
        assert!(
            line(&vm, &editor, "w /other")
                .await
                .contains("original file")
        );
        assert!(!root.join("other").exists());
        line(&vm, &editor, "wq").await;
        assert_eq!(
            std::fs::read_to_string(root.join("notes")).unwrap(),
            "text\n"
        );
    }

    #[tokio::test]
    async fn connection_commands_reach_native_editor_until_save_and_quit() {
        let root = TempLib::new("editor-interactive");
        let vm = setup(&root).await;
        let body = object(
            &vm,
            "/body.c",
            r#"
            int process_input(string command) {
                if (command == "edit") ed("/notes");
                else write_socket(command);
                return 1;
            }
        "#,
        )
        .await;
        let mut connected = connect(&vm, &body).await;
        let template = TaskTemplate::from(vm.global_state.clone());
        for input in ["edit", "a"] {
            run_command_line(
                &template,
                body.clone(),
                input.into(),
                Some(connected.connection.clone()),
            )
            .await
            .unwrap();
        }
        assert_eq!(
            crate::interpreter::editor::committed_prompt(&vm.global_state, &body).await,
            Some("")
        );

        let tx = &vm.global_state.committer_tx;
        let mut stale = CommandTask::new(
            template.clone(),
            body.clone(),
            "native editor".into(),
            Some(connected.connection.clone()),
        );
        let mut live = stale.begin_attempt(tx).await.unwrap().unwrap();
        run_command_line(
            &template,
            body.clone(),
            "concurrent edit".into(),
            Some(connected.connection.clone()),
        )
        .await
        .unwrap();
        live.disarm();
        let (result, _) = stale.commit_phase(tx, live).await.unwrap();
        assert!(matches!(result, Err(Conflict::ReadInvalidated { .. })));
        vm.global_state
            .attempt_runner
            .run(&mut stale)
            .await
            .0
            .unwrap();

        for input in [".", "wq", "ordinary input"] {
            run_command_line(
                &template,
                body.clone(),
                input.into(),
                Some(connected.connection.clone()),
            )
            .await
            .unwrap();
        }
        assert_eq!(
            crate::interpreter::editor::committed_prompt(&vm.global_state, &body).await,
            None
        );
        assert_eq!(
            std::fs::read_to_string(root.join("notes")).unwrap(),
            "concurrent edit\nnative editor\n"
        );
        assert_eq!(
            connected.rx.try_recv(),
            Ok(ConnectionOp::EditorOpen("/notes [New file]\n".into()))
        );
        for message in ["/notes written.\n", "ordinary input"] {
            assert_eq!(
                connected.rx.try_recv(),
                Ok(ConnectionOp::SendMessage(message.into()))
            );
        }
        assert!(connected.rx.try_recv().is_err());
    }
    #[tokio::test]
    async fn substitution_budget_discards_partial_changes() {
        let root = TempLib::new("editor-regex-budget");
        let original = format!("a short line\n{}\n", "a".repeat(8192));
        std::fs::write(root.join("notes"), &original).unwrap();
        let vm = setup(&root).await;
        let editor = object(&vm, "/writer.c", SCRIPT).await;
        call(&vm, &editor, "open_file", &["notes".into(), 0.into()])
            .await
            .unwrap();
        assert!(
            line(&vm, &editor, "%s/a/b/g")
                .await
                .contains("matching budget")
        );
        assert_eq!(line(&vm, &editor, "%p").await, original);
    }

    #[cfg(unix)]
    #[tokio::test]
    async fn a_committed_save_survives_dropped_effects_and_reserves_directory_aliases() {
        use std::os::unix::fs::{PermissionsExt, symlink};
        use std::time::Duration;

        let root = TempLib::new("editor-committed-save");
        std::fs::create_dir(root.join("real")).unwrap();
        symlink("real", root.join("alias")).unwrap();
        let file = root.join("real/notes");
        std::fs::write(&file, "original\n").unwrap();
        std::fs::set_permissions(&file, std::fs::Permissions::from_mode(0o600)).unwrap();

        let vm = setup(&root).await;
        let body = object(&vm, "/body.c", r#"void open() { ed("/real/notes"); }"#).await;
        let mut attached = connect(&vm, &body).await;
        let template = TaskTemplate::from(vm.global_state.clone());
        call(&vm, &body, "open", &[]).await.unwrap();
        assert!(matches!(
            attached.rx.try_recv(),
            Ok(ConnectionOp::EditorOpen(_))
        ));
        run_command_line(
            &template,
            body.clone(),
            "s/original/saved/".into(),
            Some(attached.connection.clone()),
        )
        .await
        .unwrap();

        let mut saving = CommandTask::new(
            template,
            body,
            "wq".into(),
            Some(attached.connection.clone()),
        );
        let mut live = saving
            .begin_attempt(&vm.global_state.committer_tx)
            .await
            .unwrap()
            .unwrap();
        live.disarm();
        let (committed, effects) = saving
            .commit_phase(&vm.global_state.committer_tx, live)
            .await
            .unwrap();
        committed.unwrap();

        let peer = object(&vm, "/writer.c", SCRIPT).await;
        call(&vm, &peer, "open_file", &["/alias/notes".into(), 0.into()])
            .await
            .unwrap();
        assert!(line(&vm, &peer, "wq").await.contains("Another editor save"));
        assert_eq!(std::fs::read_to_string(&file).unwrap(), "original\n");

        drop(saving);
        drop(effects);
        let result = tokio::time::timeout(Duration::from_secs(3), attached.rx.recv())
            .await
            .unwrap();
        assert_eq!(
            result,
            Some(ConnectionOp::SendMessage("/real/notes written.\n".into()))
        );
        assert_eq!(std::fs::read_to_string(&file).unwrap(), "saved\n");
        assert_eq!(
            std::fs::metadata(&file).unwrap().permissions().mode() & 0o777,
            0o600
        );

        assert_eq!(line(&vm, &peer, "wq").await, "Save staged.\n");
        assert!(line(&vm, &peer, "%p").await.contains("file changed"));
        assert_eq!(std::fs::read_to_string(&file).unwrap(), "saved\n");
    }

    #[tokio::test]
    async fn retried_input_from_a_displaced_connection_cannot_edit_the_new_session() {
        let root = TempLib::new("editor-takeover");
        let vm = setup(&root).await;
        let body = object(&vm, "/body.c", r#"void open() { ed("/notes"); }"#).await;
        let old = connect(&vm, &body).await;
        let template = TaskTemplate::from(vm.global_state.clone());
        call(&vm, &body, "open", &[]).await.unwrap();
        run_command_line(
            &template,
            body.clone(),
            "a".into(),
            Some(old.connection.clone()),
        )
        .await
        .unwrap();

        let mut delayed = CommandTask::new(
            template.clone(),
            body.clone(),
            "old connection".into(),
            Some(old.connection),
        );
        let mut live = delayed
            .begin_attempt(&vm.global_state.committer_tx)
            .await
            .unwrap()
            .unwrap();
        let new = connect(&vm, &body).await;
        call(&vm, &body, "open", &[]).await.unwrap();
        run_command_line(
            &template,
            body.clone(),
            "a".into(),
            Some(new.connection.clone()),
        )
        .await
        .unwrap();

        live.disarm();
        let (committed, _) = delayed
            .commit_phase(&vm.global_state.committer_tx, live)
            .await
            .unwrap();
        assert!(matches!(committed, Err(Conflict::ReadInvalidated { .. })));
        vm.global_state
            .attempt_runner
            .run(&mut delayed)
            .await
            .0
            .unwrap();
        for input in ["new connection", ".", "wq"] {
            run_command_line(
                &template,
                body.clone(),
                input.into(),
                Some(new.connection.clone()),
            )
            .await
            .unwrap();
        }
        assert_eq!(
            std::fs::read_to_string(root.join("notes")).unwrap(),
            "new connection\n"
        );
    }
    #[tokio::test]
    async fn interactive_save_authorizes_the_opener_in_the_editing_players_task() {
        let root = TempLib::new("editor-save-authority");
        let vm = Vm::new(temp_lib_config(&root));
        object(
            &vm,
            "/secure/master.c",
            r#"
            int valid_read() { return 1; }
            int valid_write(string path, string operation, object caller, string program) {
                return path == "/notes" && operation == "ed" &&
                    program == "/opener.c" && caller == find_object("/opener") &&
                    this_player() == find_object("/body") && previous_object() == this_player();
            }
        "#,
        )
        .await;
        object(&vm, "/opener.c", r#"void open() { ed("/notes"); }"#).await;
        let body = object(
            &vm,
            "/body.c",
            r#"
            int process_input(string line) { "/opener"->open(); return 1; }
        "#,
        )
        .await;
        let connected = connect(&vm, &body).await;
        let template = TaskTemplate::from(vm.global_state.clone());
        for input in ["edit", "a", "authorized text", ".", "wq"] {
            run_command_line(
                &template,
                body.clone(),
                input.into(),
                Some(connected.connection.clone()),
            )
            .await
            .unwrap();
        }
        assert_eq!(
            std::fs::read_to_string(root.join("notes")).unwrap(),
            "authorized text\n"
        );
    }
}
