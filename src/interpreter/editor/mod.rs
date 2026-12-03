mod buffer;
mod save;

use std::{path::PathBuf, sync::Arc};

use lpc_rs_core::lpc_path::ResolvedPath;
use lpc_rs_errors::{LpcError, Result};

use self::buffer::{Action, Buffer, MAX_BYTES};
use crate::{
    interpreter::{
        VALID_READ, VALID_WRITE,
        apply::as_actor,
        efun::file_access::authorize_resolved,
        file_view::{self, Seen},
        lpc_ref::LpcRef,
        process::Process,
        stm::{Effect, TxnHandle, VarId, WorldValue},
        task_context::{Callers, TaskContext},
    },
    telnet::{connection::Connection, ops::ConnectionOp},
};

use save::Save;
pub(crate) use save::{Delivery, Publication};

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct Authority {
    caller: LpcRef,
    program: LpcRef,
    cwd: PathBuf,
}

impl Authority {
    pub(crate) fn new(caller: &Arc<Process>, program: LpcRef, cwd: PathBuf) -> Self {
        Self {
            caller: Arc::downgrade(caller).into(),
            program,
            cwd,
        }
    }

    async fn authorize(
        &self,
        ctx: &TaskContext,
        callers: Callers,
        operation: &'static str,
        apply: &'static str,
        path: &str,
    ) -> Result<ResolvedPath> {
        let resolved = ctx
            .global_state
            .config
            .paths()
            .resolve(path, &self.cwd)
            .map_err(|_| LpcError::runtime(format!("{operation}: invalid path")))?;
        let caller = self
            .caller
            .live_object(ctx.txn())
            .ok_or_else(|| LpcError::runtime(format!("{operation}: editor caller is gone")))?;
        if !authorize_resolved(
            ctx,
            callers,
            &resolved,
            operation,
            apply,
            self.caller.clone(),
            self.program.clone(),
        )
        .await?
            || !caller.is_live(ctx.txn())
        {
            return Err(LpcError::runtime(format!(
                "{operation}: {}: permission denied",
                resolved.name()
            )));
        }
        Ok(resolved)
    }
}

#[derive(Debug, Clone)]
struct Source {
    path: ResolvedPath,
    contents: Option<Arc<str>>,
}

impl PartialEq for Source {
    fn eq(&self, other: &Self) -> bool {
        self.path.server() == other.path.server() && self.contents == other.contents
    }
}

impl Eq for Source {}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct Editor {
    id: VarId,
    buffer: Buffer,
    source: Option<Source>,
    restricted: bool,
    interactive: Option<Authority>,
    pending: bool,
    notice: String,
}

impl Editor {
    pub(crate) fn read(txn: &TxnHandle, owner: &Process) -> Option<Arc<Self>> {
        txn.with(|txn| txn.read_editor(owner.editor.id))
    }

    pub(crate) fn mode(&self) -> usize {
        self.buffer.input_line().unwrap_or(0)
    }

    pub(crate) fn prompt(&self) -> Option<&'static str> {
        self.interactive.as_ref()?;
        Some(if self.mode() == 0 { ":" } else { "" })
    }
}

pub(crate) async fn start(
    ctx: &TaskContext,
    callers: Callers,
    owner: &Process,
    authority: Authority,
    path: &str,
    restricted: bool,
    connection: Option<&Arc<Connection>>,
) -> Result<String> {
    let operation = if connection.is_some() {
        "ed"
    } else {
        "ed_start"
    };
    if Editor::read(ctx.txn(), owner).is_some() {
        return Err(LpcError::runtime(format!(
            "{operation}: an editor session is already active"
        )));
    }
    let source = if path.is_empty() {
        None
    } else {
        let path = authority
            .authorize(ctx, callers, operation, VALID_READ, path)
            .await?;
        let contents = read_source(ctx.txn(), &path)
            .await
            .map_err(|error| LpcError::runtime(format!("{operation}: {}: {error}", path.name())))?;
        Some(Source { path, contents })
    };
    if !owner.is_live(ctx.txn()) || Editor::read(ctx.txn(), owner).is_some() {
        return Err(LpcError::runtime(format!(
            "{operation}: editor owner changed during authorization"
        )));
    }
    if let Some(connection) = connection
        && !ctx
            .txn()
            .with(|txn| txn.read_connection(owner.connection.id))
            .is_some_and(|current| Arc::ptr_eq(connection, &current))
    {
        return Err(LpcError::runtime("ed: player is no longer interactive"));
    }
    let buffer = Buffer::new(
        source
            .as_ref()
            .and_then(|source| source.contents.as_deref())
            .unwrap_or(""),
    )
    .map_err(LpcError::runtime)?;
    let message = match &source {
        Some(source) if source.contents.is_none() => format!("{} [New file]\n", source.path.name()),
        Some(source) => format!("{}\n", source.path.name()),
        None => "[No file]\n".to_owned(),
    };
    ctx.txn().with(|txn| {
        txn.write_editor(
            owner.editor.id,
            Editor {
                id: VarId::new(),
                buffer,
                source,
                restricted,
                interactive: connection.map(|_| authority),
                pending: false,
                notice: String::new(),
            },
        )
    });
    Ok(message)
}

async fn read_source(txn: &TxnHandle, path: &ResolvedPath) -> std::io::Result<Option<Arc<str>>> {
    use std::io::{Error, ErrorKind};

    let bytes = match file_view::read_through_bounded(txn, path.server(), MAX_BYTES).await? {
        Seen::Missing => return Ok(None),
        seen => seen.into_bytes()?,
    };
    let text =
        std::str::from_utf8(&bytes).map_err(|error| Error::new(ErrorKind::InvalidData, error))?;
    Ok(Some(Arc::from(text)))
}

pub(crate) async fn command(
    ctx: &TaskContext,
    callers: Callers,
    owner: &Process,
    authority: &Authority,
    editor: Arc<Editor>,
    input: &str,
) -> Result<String> {
    if editor.pending {
        return Ok("Save in progress.\n".to_owned());
    }
    let mut next = (*editor).clone();
    let mut output = std::mem::take(&mut next.notice);
    match next.buffer.command(input) {
        Ok(Action::Output(message)) => output.push_str(&message),
        Ok(Action::Filename) => {
            let filename = next
                .source
                .as_ref()
                .map_or("[No file]", |source| source.path.name().as_str());
            output.push_str(filename);
            output.push('\n');
        }
        Ok(Action::Quit) => {
            ctx.txn().with(|txn| txn.drop_var(owner.editor.id));
            return Ok(output);
        }
        Ok(Action::Save { path, quit }) => {
            let path = if path.is_empty() {
                let Some(source) = &next.source else {
                    return Ok(output + "Specify a filename.\n");
                };
                source.path.name().as_str()
            } else {
                path
            };
            let operation = if next.interactive.is_some() {
                "ed"
            } else {
                "ed_cmd"
            };
            let path = authority
                .authorize(ctx, callers, operation, VALID_WRITE, path)
                .await?;
            if !Editor::read(ctx.txn(), owner).is_some_and(|current| Arc::ptr_eq(&current, &editor))
            {
                return Err(LpcError::runtime(format!(
                    "{operation}: editor changed during authorization"
                )));
            }
            let same_path = next
                .source
                .as_ref()
                .filter(|source| source.path.server() == path.server());
            if next.restricted && same_path.is_none() {
                return Ok(output + "Restricted editor can only save to its original file.\n");
            }
            let save = Save::new(
                owner.editor.id,
                next.id,
                path,
                same_path.and_then(|source| source.contents.clone()),
                next.buffer.text(),
                quit,
            )
            .await
            .map_err(|error| LpcError::runtime(format!("{operation}: {error}")))?;
            let channel = next.interactive.as_ref().and_then(|_| {
                ctx.txn()
                    .with(|txn| txn.read_connection(owner.connection.id))
                    .map(|connection| connection.sender())
            });
            if !save.stage(ctx, channel) {
                return Ok(output + "Another editor save is in progress for that file.\n");
            }
            next.pending = true;
            if next.interactive.is_none() {
                output.push_str("Save staged.\n");
            }
        }
        Err(error) => {
            next = (*editor).clone();
            next.notice.clear();
            output.push_str(&error);
            output.push('\n');
        }
    }
    if next != *editor {
        ctx.txn()
            .with(|txn| txn.write_editor(owner.editor.id, next));
    }
    Ok(output)
}

pub(crate) async fn dispatch(
    ctx: &TaskContext,
    owner: &Arc<Process>,
    origin: Option<&Arc<Connection>>,
    line: &str,
) -> Result<bool> {
    let Some(editor) = Editor::read(ctx.txn(), owner) else {
        return Ok(false);
    };
    let Some(authority) = editor.interactive.clone() else {
        return Ok(false);
    };
    let Some(connection) = ctx
        .txn()
        .with(|txn| txn.read_connection(owner.connection.id))
    else {
        return Ok(true);
    };
    if origin.is_none_or(|origin| !Arc::ptr_eq(origin, &connection)) {
        return Ok(true);
    }
    let output = command(ctx, as_actor(ctx, owner), owner, &authority, editor, line).await?;
    if !output.is_empty() {
        record_output(ctx, &connection, output);
    }
    Ok(true)
}

pub(crate) fn record_output(ctx: &TaskContext, connection: &Connection, output: String) {
    ctx.txn().with(|txn| {
        txn.record_effect(Effect::Socket {
            op: ConnectionOp::SendMessage(output),
            tx: connection.sender(),
        })
    });
}

pub(crate) async fn committed_prompt(
    global: &crate::interpreter::vm::global_state::GlobalState,
    process: &Process,
) -> Option<&'static str> {
    let live = crate::interpreter::stm::start_txn(&global.committer_tx)
        .await
        .ok()?;
    match live.inner.read(process.editor.id)? {
        WorldValue::Editor(editor) => editor.prompt(),
        _ => None,
    }
}
