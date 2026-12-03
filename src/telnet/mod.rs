pub mod connection;
pub mod ops;

mod listener;
mod outbox;

use std::{
    net::SocketAddr,
    sync::{Arc, OnceLock},
    time::Duration,
};

use indexmap::IndexMap;
use lpc_rs_core::LpcIntInner;
use lpc_rs_telnet::{Event, InputMode, MAX_LINE, Op, Session};
use lpc_rs_utils::lpc_string::LpcString;
use tokio::{
    io::{AsyncRead, AsyncReadExt, AsyncWrite, AsyncWriteExt},
    net::ToSocketAddrs,
    sync::mpsc,
};
use tracing::{error, info, instrument, trace, warn};

use crate::{
    command::command_task::run_command_line,
    compile_time_config::DRIVER_VERSION,
    interpreter::{
        GET_MUD_STATS, GMCP, NET_DEAD, WINDOW_SIZE, WRITE_PROMPT,
        lpc_ref::LpcRef,
        process::Process,
        task::{
            apply_function::{applied_in_master, apply_function_by_name, report_runtime_error},
            task_template::TaskTemplate,
        },
        vm::vm_op::VmOp,
    },
    telnet::{
        connection::{Connection, InputTo},
        ops::ConnectionOp,
        outbox::Outbox,
    },
};

/// The listener: accepts clients and runs one loop per connection.
#[derive(Debug, Default)]
pub struct Telnet {
    /// Dropping the acceptors leaves established connections running.
    handle: OnceLock<listener::Acceptors>,
}

/// Which side ended a connection.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Departure {
    /// The driver closed it: a `Close`, or a login that could not start.
    Server,
    /// The client's socket ended or failed.
    Client,
    /// The driver closed it for idling past `max_idle_time`; the body is
    /// told with `net_dead`.
    Idle,
}

/// What an op told the loop to do next.
enum Flow {
    /// Keep reading.
    Continue,
    /// Stop; who ended it.
    Leave(Departure),
}

/// How long a departing loop waits for the client to take its goodbye —
/// under `Vm::shutdown`'s drain, so a stuck client's loop still leaves the
/// registry inside it.
const GOODBYE_FLUSH: Duration = Duration::from_secs(1);

/// The one line an idle-kicked client gets before the close.
const IDLE_KICKED: &str = "*** Disconnected: idle too long ***\n";

// Queued at the driver-shutdown close; a lone destruct stays silent.
const SHUTDOWN_NOTICE: &str = "*** Server shutting down ***\n";

/// What one `select!` produced; acted on after it, so no arm holds a borrow
/// the handling needs.
enum Turn {
    /// An op from the VM side; `None` is the channel closing.
    Op(Option<ConnectionOp>),
    /// A socket read into the buffer.
    Read(std::io::Result<usize>),
    /// A socket write of what was pending.
    Wrote(std::io::Result<usize>),
    Flushed(std::io::Result<()>),
    /// The idle deadline passed with no line of input.
    Idle,
}

impl Telnet {
    /// Creates a new [`Telnet`] instance.
    pub fn new() -> Self {
        Self::default()
    }

    /// Start the configured plaintext and TLS listeners, binding plaintext at `address`.
    /// Invalid TLS material or either bind failure leaves both listeners stopped.
    /// A second call is a no-op.
    pub async fn run<A>(&self, address: A, template: TaskTemplate) -> lpc_rs_errors::Result<()>
    where
        A: ToSocketAddrs + Send + 'static,
    {
        if self.handle.get().is_some() {
            return Ok(());
        }

        let handle = listener::bind(address, template).await?;
        if self.handle.set(handle).is_err() {
            warn!("telnet started twice; stopping the second set of listeners");
        }
        Ok(())
    }

    /// Look the client's name up on the blocking pool and record it on
    /// `connection`; an address with no PTR record leaves it unnamed.
    fn resolve_host_name(connection: Arc<Connection>) {
        let ip = connection.address.ip();
        tokio::spawn(async move {
            let looked_up = tokio::task::spawn_blocking(move || dns_lookup::lookup_addr(&ip)).await;
            if let Ok(Ok(name)) = looked_up
                && name != ip.to_string()
            {
                connection.set_host_name(name);
            }
        });
    }

    /// Start the main loop for a single user's connection. Handles sends and receives.
    #[instrument(skip(stream, template))]
    async fn connection_loop<S>(stream: S, remote_ip: SocketAddr, template: TaskTemplate)
    where
        S: AsyncRead + AsyncWrite + Unpin + Send + 'static,
    {
        let (mut reader, mut writer) = tokio::io::split(stream);
        let mut session = Session::new();
        let (connection_tx, mut connection_rx) = mpsc::unbounded_channel::<ConnectionOp>();
        let connection = Arc::new(Connection::new(remote_ip, connection_tx));
        Self::resolve_host_name(connection.clone());
        let global_state = template.global_state.clone();
        let mut outbox = Outbox::new(connection.clone(), global_state.config.max_pending_output);
        let max_idle_time = global_state.config.max_idle_time;
        global_state.registry.insert(connection.clone());

        if global_state
            .tx
            .send(VmOp::InitiateLogin(connection.clone()))
            .await
            .is_err()
        {
            error!("Failed to send VmOp::InitiateLogin. Dropping connection.");
            session.send(Op::Text(
                "The server is currently unable to accept new connections. Please try again shortly.\n",
            ));
            say_goodbye(&mut writer, &mut session, &mut outbox, remote_ip).await;
            Self::leave(&connection, &template, Departure::Server, false).await;
            return;
        }

        let mut shutting_down = false;
        let mut needs_flush = false;
        let mut buf = [0u8; 4096];
        // The master's MSSP contribution, run at most once per connection.
        let mut mud_stats: Option<IndexMap<String, Vec<String>>> = None;

        let departure = loop {
            // Every turn's drain; the first carries the session's offers.
            outbox.fill_from(&mut session);
            let turn = tokio::select! {
                op = connection_rx.recv() => Turn::Op(op),
                read = reader.read(&mut buf), if !outbox.is_overflowed()
                    && (connection.is_logged_in() || !session.has_pending_input()) => Turn::Read(read),
                wrote = async {
                    if needs_flush { Turn::Flushed(writer.flush().await) }
                    else { Turn::Wrote(writer.write(outbox.pending()).await) }
                }, if needs_flush || !outbox.pending().is_empty() => wrote,
                _ = idle_deadline(&connection, max_idle_time), if max_idle_time != 0 => Turn::Idle,
            };
            let mut flow = match turn {
                Turn::Op(op) => {
                    Self::handle_op(
                        op,
                        &mut session,
                        &connection,
                        &template,
                        &mut shutting_down,
                        &mut outbox,
                    )
                    .await
                }
                Turn::Read(Ok(0)) => {
                    info!("Connection closed by {}.", &remote_ip);
                    Flow::Leave(Departure::Client)
                }
                Turn::Read(Ok(n)) => {
                    session.feed(&buf[..n]);
                    connection.refresh(&session);
                    Flow::Continue
                }
                Turn::Read(Err(e)) => {
                    warn!("User input error for {}: {:?}", &remote_ip, e);
                    Flow::Leave(Departure::Client)
                }
                Turn::Wrote(Ok(n)) if n > 0 => {
                    outbox.wrote(n);
                    needs_flush = true;
                    Flow::Continue
                }
                Turn::Flushed(Ok(())) => {
                    needs_flush = false;
                    Flow::Continue
                }
                Turn::Flushed(Err(e)) => {
                    warn!("Failed to flush to {remote_ip}: {e}");
                    Flow::Leave(Departure::Client)
                }
                Turn::Wrote(Ok(_)) => {
                    warn!("{} took no bytes; closing", &remote_ip);
                    Flow::Leave(Departure::Client)
                }
                Turn::Wrote(Err(e)) => {
                    warn!("Failed to send to {}: {}", &remote_ip, e);
                    Flow::Leave(Departure::Client)
                }
                Turn::Idle => {
                    info!(
                        "{} sent nothing for {max_idle_time} seconds; disconnecting",
                        &remote_ip
                    );
                    // Directly on the session — `outbox.send` would drop it
                    // for an overflowed client, the paradigm idler.
                    connection.observe(IDLE_KICKED, "output", false);
                    session.send(Op::Text(IDLE_KICKED));
                    Flow::Leave(Departure::Idle)
                }
            };

            loop {
                // Callback effects choose the mode for the remaining buffered bytes.
                while matches!(flow, Flow::Continue) {
                    let Ok(op) = connection_rx.try_recv() else {
                        break;
                    };
                    flow = Self::handle_op(
                        Some(op),
                        &mut session,
                        &connection,
                        &template,
                        &mut shutting_down,
                        &mut outbox,
                    )
                    .await;
                }
                if matches!(flow, Flow::Leave(_)) {
                    break;
                }
                let event = if connection.is_logged_in() {
                    session.next_event()
                } else {
                    session.next_protocol_event()
                };
                let Some(event) = event else {
                    break;
                };
                Self::handle_event(
                    event,
                    &mut session,
                    &connection,
                    &template,
                    shutting_down,
                    &mut mud_stats,
                )
                .await;
            }

            if let Flow::Leave(departure) = flow {
                // The driver's close sends what was queued first; a client
                // that left cannot hear it.
                if departure != Departure::Client {
                    say_goodbye(&mut writer, &mut session, &mut outbox, remote_ip).await;
                }
                break departure;
            }
        };

        Self::leave(&connection, &template, departure, shutting_down).await;
    }

    /// One op from the VM side; `None` is the channel closing.
    async fn handle_op(
        op: Option<ConnectionOp>,
        session: &mut Session,
        connection: &Connection,
        template: &TaskTemplate,
        shutting_down: &mut bool,
        outbox: &mut Outbox,
    ) -> Flow {
        trace!("Received message from VM: {:?}", op);
        match op {
            Some(ConnectionOp::StartSnoop(registration)) => {
                registration
                    .activate(&template.global_state, connection)
                    .await;
            }
            Some(ConnectionOp::StopSnoop(id)) => connection.stop_snoop(id),
            Some(ConnectionOp::SendMessage(msg)) => outbox.send(session, Op::Text(&msg)),
            Some(ConnectionOp::EditorOpen(banner)) => {
                outbox.send(session, Op::Text(&banner));
                connection.request_prompt();
            }
            Some(ConnectionOp::InputTo(input_to)) => {
                connection.set_input_to(Some(input_to));
                Self::sync_input_mode(session, connection);
            }
            Some(ConnectionOp::Gmcp { package, payload }) => outbox.send(
                session,
                Op::Gmcp {
                    package: &package,
                    payload: &payload,
                },
            ),
            Some(ConnectionOp::Mxp(markup)) => outbox.send(session, Op::Mxp(&markup)),
            Some(ConnectionOp::Prompt(text)) => outbox.send(session, Op::Prompt(&text)),
            Some(ConnectionOp::Attached) => {
                if let Some((cols, rows)) = session.naws()
                    && !*shutting_down
                {
                    Self::window_size(cols, rows, connection, template).await;
                }
            }
            Some(ConnectionOp::PromptCycle) => {
                connection.prompt_dequeued();
                Self::sync_input_mode(session, connection);
                // A prompt for a client that is not reading would be dropped.
                if !*shutting_down && !outbox.is_overflowed() {
                    Self::prompt_cycle(session, connection, template).await;
                }
            }
            Some(ConnectionOp::Shutdown) => {
                *shutting_down = true;
                trace!("Shutting down connection for {}", connection.address);
            }
            Some(ConnectionOp::Close) => {
                info!("Closing connection for {}.", connection.address);
                if *shutting_down {
                    connection.observe(SHUTDOWN_NOTICE, "output", false);
                    session.send(Op::Text(SHUTDOWN_NOTICE));
                }
                return Flow::Leave(Departure::Server);
            }
            // Unreachable while the loop holds its own `Connection` (the
            // last sender); kept for `recv`'s type.
            None => {
                info!(
                    "Channel closed for {}. Closing connection.",
                    connection.address
                );
                return Flow::Leave(Departure::Server);
            }
        }
        Flow::Continue
    }

    /// Every exit path: unbind whatever body the connection had, tell it
    /// if the link died on it, then leave the registry.
    async fn leave(
        connection: &Arc<Connection>,
        template: &TaskTemplate,
        departure: Departure,
        shutting_down: bool,
    ) {
        let global_state = &template.global_state;
        connection.take_input_to();
        let body = global_state.detach(connection, None).await;
        trace!(
            "{} left ({departure:?}); a body was bound: {}",
            connection.address,
            body.is_some()
        );
        if let Some(body) = body
            && matches!(departure, Departure::Client | Departure::Idle)
            && !shutting_down
        {
            Self::net_dead(body, template).await;
        }
        if !global_state.registry.remove(connection) {
            trace!(
                "{} left after a reconnect took its address",
                connection.address
            );
        }
    }

    /// `net_dead()` on the body the client left; it is no longer
    /// interactive by the time it runs.
    async fn net_dead(body: Arc<Process>, template: &TaskTemplate) {
        Self::apply_on(body, NET_DEAD, &[], template).await;
    }

    /// Apply `name` on `body` as `this_player`; the value it returned, 0
    /// when it errored (the error is reported), or `None` when nothing in
    /// `body`'s shadow chain defines it.
    async fn apply_on(
        body: Arc<Process>,
        name: &str,
        args: &[LpcRef],
        template: &TaskTemplate,
    ) -> Option<LpcRef> {
        let template = template.clone();
        template.set_this_player(Some(body.clone()));
        let timeout = template.global_state.config.max_execution_time;
        match apply_function_by_name(name, args, body.clone(), template.clone(), Some(timeout))
            .await
        {
            Some(Ok(value)) => Some(value),
            Some(Err(e)) => {
                let nil = LpcRef::nil(template.global_state.config.null_mode);
                report_runtime_error(&e, Some(body), template).await;
                Some(nil)
            }
            None => None,
        }
    }

    /// One thing the client did.
    async fn handle_event(
        event: Event,
        session: &mut Session,
        connection: &Arc<Connection>,
        template: &TaskTemplate,
        shutting_down: bool,
        mud_stats: &mut Option<IndexMap<String, Vec<String>>>,
    ) {
        let line_event = matches!(&event, Event::Line(_));
        match event {
            Event::Line(line) | Event::Character(line) => {
                connection.mark_line();
                if shutting_down {
                    return;
                }
                let pending = connection.take_input_to();
                if !pending.as_ref().is_some_and(|input| input.no_echo) {
                    connection.observe(&line, "input", line_event);
                }
                if let Some(input_to) = pending {
                    Self::resolve_input_to(&input_to, &line, session, connection, template).await;
                    connection.request_prompt();
                    return;
                }
                let Some(proc) = connection.body() else {
                    warn!("No process for connection. Ignoring input.");
                    return;
                };
                let template = template.clone();
                template.set_this_player(Some(proc.clone()));
                if let Err(e) =
                    run_command_line(&template, proc, line, Some(connection.clone())).await
                {
                    report_runtime_error(&e, connection.body(), template.clone()).await;
                }
                connection.request_prompt();
            }
            Event::LineTruncated => warn!(
                "Input from {} exceeded {} bytes; the rest was dropped",
                connection.address, MAX_LINE
            ),
            Event::Naws { cols, rows } => {
                if !shutting_down {
                    Self::window_size(cols, rows, connection, template).await;
                }
            }
            Event::Charset(name) => trace!("{} charset is {}", connection.address, name),
            Event::Gmcp { package, payload } => {
                if shutting_down {
                    return;
                }
                let args = [
                    LpcString::from(package).into(),
                    LpcString::from(payload).into(),
                ];
                Self::apply_on_body(GMCP, &args, connection, template).await;
            }
            Event::MsspRequested => {
                Self::mssp(
                    session,
                    template,
                    template.global_state.registry.logged_in(),
                    shutting_down,
                    mud_stats,
                )
                .await
            }
        }
    }

    /// Answer MSSP: the driver's defaults under whatever the master's
    /// `get_mud_stats()` says, or the defaults alone while shutting down.
    /// `mud_stats` carries the master's answer across requests — it runs
    /// once per connection, so a toggling client cannot re-run the apply.
    async fn mssp(
        session: &mut Session,
        template: &TaskTemplate,
        players: usize,
        shutting_down: bool,
        mud_stats: &mut Option<IndexMap<String, Vec<String>>>,
    ) {
        let global_state = &template.global_state;
        let uptime = global_state
            .booted_at
            .duration_since(std::time::UNIX_EPOCH)
            .map(|d| d.as_secs())
            .unwrap_or(0);
        let mut vars: IndexMap<String, Vec<String>> = IndexMap::new();
        vars.insert("NAME".into(), vec!["lpc-rs".into()]);
        vars.insert("PLAYERS".into(), vec![players.to_string()]);
        vars.insert("UPTIME".into(), vec![uptime.to_string()]);
        let config = &global_state.config;
        let port = if config.telnet_enabled {
            config.port
        } else {
            config.tls.as_ref().map_or(config.port, |tls| tls.port)
        };
        vars.insert("PORT".into(), vec![port.to_string()]);
        vars.insert("CODEBASE".into(), vec![DRIVER_VERSION.to_owned()]);

        if mud_stats.is_none() && !shutting_down {
            let mut overrides = IndexMap::new();
            Self::mud_stats_into(&mut overrides, template).await;
            *mud_stats = Some(overrides);
        }
        if let Some(overrides) = mud_stats.as_ref() {
            for (key, values) in overrides {
                vars.insert(key.clone(), values.clone());
            }
        }

        let borrowed: Vec<(&str, Vec<&str>)> = vars
            .iter()
            .map(|(k, v)| (k.as_str(), v.iter().map(String::as_str).collect()))
            .collect();
        let pairs: Vec<(&str, &[&str])> =
            borrowed.iter().map(|(k, v)| (*k, v.as_slice())).collect();
        session.send(Op::Mssp(&pairs));
    }

    /// The master's `get_mud_stats()` mapping over `vars`. A string or int
    /// value is one MSSP value; an array value is many, one per string/int
    /// element. Any other value, and any other array element, is logged and
    /// skipped; a master with no mapping to give leaves `vars` untouched.
    async fn mud_stats_into(vars: &mut IndexMap<String, Vec<String>>, template: &TaskTemplate) {
        let global_state = &template.global_state;
        let timeout = global_state.config.max_execution_time;
        let applied =
            match applied_in_master(GET_MUD_STATS, &[], template.clone(), Some(timeout)).await {
                Some(Ok(applied)) => applied,
                Some(Err(e)) => {
                    global_state
                        .config
                        .debug_log(format!("get_mud_stats failed: {}", e.diagnostic_string()))
                        .await;
                    return;
                }
                None => return,
            };
        let Some(mapping) = applied.mapping() else {
            global_state
                .config
                .debug_log(format!(
                    "get_mud_stats returned a {}; defaults only",
                    applied.value().type_name()
                ))
                .await;
            return;
        };
        for (key, value) in mapping.iter() {
            let values = match value {
                LpcRef::String(_) | LpcRef::Int(_) => vec![value.to_string()],
                LpcRef::Array(_) => match applied.read_array(value) {
                    Some(array) => {
                        let mut elements = Vec::new();
                        for element in array.iter() {
                            match element {
                                LpcRef::String(_) | LpcRef::Int(_) => {
                                    elements.push(element.to_string())
                                }
                                other => {
                                    global_state
                                        .config
                                        .debug_log(format!(
                                            "get_mud_stats: {key} has a {} element; skipped",
                                            other.type_name()
                                        ))
                                        .await;
                                }
                            }
                        }
                        elements
                    }
                    None => continue,
                },
                other => {
                    global_state
                        .config
                        .debug_log(format!(
                            "get_mud_stats: {key} is a {}; skipped",
                            other.type_name()
                        ))
                        .await;
                    continue;
                }
            };
            vars.insert(key.to_string(), values);
        }
    }

    /// `apply_on` the bound body; no body is a trace.
    async fn apply_on_body(
        name: &str,
        args: &[LpcRef],
        connection: &Connection,
        template: &TaskTemplate,
    ) {
        let Some(body) = connection.body() else {
            trace!("{} has no body for {name}", connection.address);
            return;
        };
        Self::apply_on(body, name, args, template).await;
    }

    /// `window_size(cols, rows)` on the bound body.
    async fn window_size(cols: u16, rows: u16, connection: &Connection, template: &TaskTemplate) {
        let args = [
            LpcRef::from(cols as LpcIntInner),
            LpcRef::from(rows as LpcIntInner),
        ];
        Self::apply_on_body(WINDOW_SIZE, &args, connection, template).await;
    }

    /// The mark alone behind a pending input callback; else the body's
    /// `write_prompt`, whose text is queued so its own output goes first;
    /// a body without the apply gets nothing.
    async fn prompt_cycle(session: &mut Session, connection: &Connection, template: &TaskTemplate) {
        if connection.awaits_input() {
            session.send(Op::Prompt(""));
            return;
        }
        let Some(body) = connection.body() else {
            return;
        };
        if let Some(prompt) =
            crate::interpreter::editor::committed_prompt(&template.global_state, &body).await
        {
            let _ = connection.send(ConnectionOp::Prompt(prompt.to_owned()));
            return;
        }
        let Some(answer) = Self::apply_on(body, WRITE_PROMPT, &[], template).await else {
            return;
        };
        let text = match answer {
            LpcRef::String(s) => s.to_str().to_owned(),
            _ => String::new(),
        };
        let _ = connection.send(ConnectionOp::Prompt(text));
    }

    fn sync_input_mode(session: &mut Session, connection: &Connection) {
        let input = connection.input_to();
        session.set_input_mode(input.as_ref().map_or(InputMode::Line, |input| input.mode));
        session.send(if input.is_some_and(|input| input.no_echo) {
            Op::EchoOff
        } else {
            Op::EchoOn
        });
    }

    async fn resolve_input_to(
        input_to: &InputTo,
        msg: &str,
        session: &mut Session,
        connection: &Connection,
        template: &TaskTemplate,
    ) {
        let template = template.clone();
        template.set_this_player(connection.body());
        let input: LpcRef = LpcString::from(msg).into();
        let prepared = template
            .global_state
            .prepare_function_ptr(
                &input_to.ptr,
                std::slice::from_ref(&input),
                connection.body(),
            )
            .await;
        let prepared = match prepared {
            Ok(Some(prepared)) => prepared,
            Ok(None) => return,
            Err(e) => {
                report_runtime_error(&e, connection.body(), template.clone()).await;
                connection.observe("Canceled.\n", "output", false);
                session.send(Op::Text("Canceled.\n"));
                return;
            }
        };

        let process = prepared.context.process.clone();
        let max_execution_time = template.global_state.config.max_execution_time;
        let result = prepared.execute(max_execution_time).await;

        if let Err(e) = result {
            report_runtime_error(&e, Some(process), template.clone()).await;
        }
    }

    /// Stops the telnet server. This will disable new connections, but will _not_
    /// drop any of the existing connections.
    pub fn shutdown(&mut self) {
        info!("Shutting down telnet server & disabling new connections");
        self.handle.take();
    }
}

/// What is pending, for a client that is reading; one that is not gets
/// `GOODBYE_FLUSH` of patience and then nothing.
async fn say_goodbye<W: AsyncWrite + Unpin>(
    writer: &mut W,
    session: &mut Session,
    outbox: &mut Outbox,
    address: SocketAddr,
) {
    outbox.fill_from(session);
    match tokio::time::timeout(GOODBYE_FLUSH, async {
        writer.write_all(outbox.pending()).await?;
        writer.shutdown().await
    })
    .await
    {
        Ok(Ok(())) => {}
        Ok(Err(e)) => trace!("goodbye to {address} failed: {e}"),
        Err(_) => info!("{address} did not take its goodbye within {GOODBYE_FLUSH:?}"),
    }
}

/// Resolves once `connection` has gone `max_idle_time` whole seconds with
/// no line of input; recreated every select turn, so each line pushes it
/// out.
async fn idle_deadline(connection: &Connection, max_idle_time: u64) {
    tokio::time::sleep(Duration::from_secs(
        max_idle_time.saturating_sub(connection.idle()),
    ))
    .await
}

#[cfg(test)]
mod tests {
    use std::net::ToSocketAddrs;

    use indoc::indoc;
    use thin_vec::thin_vec;

    use super::*;
    use crate::{
        interpreter::{
            CommittedReader,
            function_type::{function_address::FunctionAddress, function_ptr::FunctionPtrBuilder},
            lpc_ref::LpcRef,
            vm::Vm,
        },
        test_support::test_config,
    };

    #[tokio::test]
    async fn test_resolve_input_to() {
        let code = indoc! { r#"
            int i = 123;

            void foo() {
                i += 42;
            }
        "# };

        let vm = Vm::new(test_config());

        let r = vm.initialize_process_from_code("/foo/bar.c", code).await;
        let proc = r.unwrap().context.process;
        let func = proc
            .initial_program()
            .lookup_function("foo")
            .unwrap()
            .clone();

        let ptr = FunctionPtrBuilder::default()
            .address(FunctionAddress::local(
                &proc,
                func.clone(),
                &crate::interpreter::stm::TxnHandle::default(),
            ))
            .build()
            .unwrap();

        let (connection_tx, _connection_rx) = mpsc::unbounded_channel();

        let mut session = Session::new();

        let addr = "127.0.0.1:12343".to_socket_addrs().unwrap().next().unwrap();
        let connection = Connection::new(addr, connection_tx);
        let input_to = InputTo {
            ptr: Arc::new(ptr),
            no_echo: false,
            mode: InputMode::Line,
        };

        Telnet::resolve_input_to(
            &input_to,
            "hello",
            &mut session,
            &connection,
            &TaskTemplate::from(vm.global_state.clone()),
        )
        .await;

        assert_eq!(
            vm.global_state.committed_global(&proc, 0u16),
            LpcRef::from(165)
        );
    }

    /// The callback is entered for the pointer's owner; the receiver is
    /// another object, so the owner is told apart from it.
    #[tokio::test]
    async fn an_input_to_callback_sees_its_owner() {
        let vm = Vm::new(test_config());
        let owner = vm
            .initialize_process_from_code("/foo/asker.c", "void create() {}")
            .await
            .unwrap()
            .context
            .process;
        let proc = vm
            .initialize_process_from_code(
                "/foo/hearer.c",
                r#"
                string seen;
                string entered;
                void heard(string s) {
                    seen = file_name(previous_object());
                    entered = origin();
                }
                "#,
            )
            .await
            .unwrap()
            .context
            .process;
        let func = proc
            .initial_program()
            .lookup_function("heard")
            .unwrap()
            .clone();
        let ptr = FunctionPtrBuilder::default()
            .owner(Arc::downgrade(&owner))
            .address(FunctionAddress::local(
                &proc,
                func,
                &crate::interpreter::stm::TxnHandle::default(),
            ))
            .build()
            .unwrap();
        let (connection_tx, _connection_rx) = mpsc::unbounded_channel();
        let mut session = Session::new();
        let addr = "127.0.0.1:12344".to_socket_addrs().unwrap().next().unwrap();
        let connection = Connection::new(addr, connection_tx);
        let input_to = InputTo {
            ptr: Arc::new(ptr),
            no_echo: false,
            mode: InputMode::Line,
        };

        Telnet::resolve_input_to(
            &input_to,
            "hello",
            &mut session,
            &connection,
            &TaskTemplate::from(vm.global_state.clone()),
        )
        .await;

        assert_eq!(
            vm.global_state.committed_global(&proc, 0u16),
            LpcRef::from("/foo/asker")
        );
        assert_eq!(
            vm.global_state.committed_global(&proc, 1u16),
            LpcRef::from("driver")
        );
    }

    /// A receiver `input_to` cannot call is the master's to hear about.
    mod reporting {
        use bytes::BytesMut;

        use super::*;
        use crate::test_support::{TempLib, committed_string, connect, temp_lib_config};

        #[tokio::test]
        async fn command_timeouts_reach_the_player_with_the_cancelled_initializers_trace() {
            use lpc_rs_utils::{config::ConfigBuilder, debug_log::DebugLog};

            for handler in [
                None,
                Some("void runtime_error(string e, object ob, string prog, string file) {}"),
                Some("void error_handler(mapping e) { throw(\"handler failed\"); }"),
                Some("void error_handler(mapping e) { while (1) {} }"),
                Some(
                    "void error_handler(mapping e) { tell_object(this_interactive(), e[\"diagnostic\"]); }",
                ),
            ] {
                let vm = Vm::new(
                    crate::test_config_builder!()
                        .max_execution_time(100_u64)
                        .debug_log(DebugLog::new(tokio::io::sink()))
                        .build()
                        .unwrap(),
                );
                if let Some(code) = handler {
                    vm.initialize_process_from_code("/secure/master.c", code)
                        .await
                        .unwrap();
                }
                vm.create_process_from_code("/npc.c", "void create() { while (1) {} }")
                    .await
                    .unwrap();
                vm.create_process_from_code(
                    "/room.c",
                    r#"
                    void reset_room() { clone_object("/npc"); }
                    void create_room() { reset_room(); }
                    void create() { create_room(); }
                    void poke() {}
                "#,
                )
                .await
                .unwrap();
                let player = vm
                    .initialize_process_from_code(
                        "/player.c",
                        r#"
                    int touched;
                    void catch_tell(string message) { write_socket(message); }
                    int process_input(string line) {
                        if (line == "hang") {
                            touched = 1;
                            write_socket("uncommitted output");
                            "/room"->poke();
                        } else {
                            touched = 2;
                            write_socket("ready");
                        }
                        return 1;
                    }
                "#,
                    )
                    .await
                    .unwrap()
                    .context
                    .process;
                let mut connected = connect(&vm, &player).await;
                let template = TaskTemplate::from(vm.global_state.clone());
                let mut session = Session::new();
                Telnet::handle_event(
                    Event::Line("hang".into()),
                    &mut session,
                    &connected.connection,
                    &template,
                    false,
                    &mut None,
                )
                .await;

                let ConnectionOp::SendMessage(message) = connected.rx.try_recv().unwrap() else {
                    panic!("the timeout must be sent before the prompt");
                };
                assert!(
                    message.contains("runtime error: evaluation limit"),
                    "{message}"
                );
                assert!(message.contains("/npc.c:1:"), "{message}");
                assert!(message.contains("while (1)"), "{message}");
                for function in ["process_input()", "create_room()", "reset_room()"] {
                    assert!(message.contains(function), "{message}");
                }
                assert!(message.contains("0 conflict(s)"), "{message}");
                assert_eq!(connected.rx.try_recv(), Ok(ConnectionOp::PromptCycle));
                connected.connection.prompt_dequeued();
                assert!(
                    connected.rx.try_recv().is_err(),
                    "report the error exactly once"
                );
                assert_eq!(
                    vm.global_state.committed_global(&player, 0u16),
                    LpcRef::from(0)
                );

                Telnet::handle_event(
                    Event::Line("look".into()),
                    &mut session,
                    &connected.connection,
                    &template,
                    false,
                    &mut None,
                )
                .await;
                assert_eq!(
                    connected.rx.try_recv(),
                    Ok(ConnectionOp::SendMessage("ready".into()))
                );
                assert_eq!(
                    vm.global_state.committed_global(&player, 0u16),
                    LpcRef::from(2)
                );
                assert_eq!(
                    crate::interpreter::stm::committer_stats(&vm.global_state.committer_tx)
                        .await
                        .unwrap()
                        .live_snapshots,
                    0
                );
            }
        }

        #[tokio::test]
        async fn a_refused_receiver_is_reported_and_canceled() {
            let root = TempLib::new("input-to-refused");
            std::fs::write(root.join("refused.c"), "void f(string s) {}\n").unwrap();
            let vm = Vm::new(temp_lib_config(&root));
            let master = vm
                .global_state
                .initialize_process_from_code(
                    "/secure/master.c",
                    r#"
                    string error; mixed blamed; object recipient;
                    int valid_load(string path, string func, object caller, mixed program) {
                        return path != "/refused.c";
                    }
                    void error_handler(mapping e) {
                        error = e["error"]; blamed = e["object"];
                        recipient = this_interactive();
                        if (recipient) tell_object(recipient, error);
                    }
                "#,
                )
                .await
                .unwrap()
                .context
                .process;
            let body = vm
                .global_state
                .initialize_process_from_code("/body.c", "void create() {}")
                .await
                .unwrap()
                .context
                .process;
            let mut connected = connect(&vm, &body).await;
            let ptr = FunctionPtrBuilder::default()
                .owner(Arc::downgrade(&body))
                .address(FunctionAddress::Dynamic("f".into()))
                .partial_args(thin_vec![Some("/refused".into())])
                .build()
                .unwrap();
            let input_to = InputTo {
                ptr: Arc::new(ptr),
                no_echo: false,
                mode: InputMode::Line,
            };
            let mut session = Session::new();

            Telnet::resolve_input_to(
                &input_to,
                "hello",
                &mut session,
                &connected.connection,
                &TaskTemplate::from(vm.global_state.clone()),
            )
            .await;

            let error = committed_string(&vm, &master, 0);
            assert!(error.contains("permission denied"), "{error}");
            assert_eq!(
                vm.global_state.committed_global(&master, 1u16),
                LpcRef::from(Arc::downgrade(&body)),
                "blamed on the player"
            );
            assert_eq!(
                vm.global_state.committed_global(&master, 2u16),
                LpcRef::from(Arc::downgrade(&body))
            );
            assert_eq!(
                connected.rx.try_recv(),
                Ok(ConnectionOp::SendMessage(error))
            );
            let mut out = BytesMut::new();
            session.drain_output(&mut out);
            assert!(String::from_utf8_lossy(&out).contains("Canceled."));
        }

        #[tokio::test]
        async fn input_to_errors_preserve_the_recipient_when_the_callback_runs_in_another_object() {
            use lpc_rs_utils::config::ConfigBuilder;

            for failure in ["throw(\"callback failed\");", "while (1) {}"] {
                let vm = Vm::new(
                    crate::test_config_builder!()
                        .max_execution_time(100_u64)
                        .build()
                        .unwrap(),
                );
                let master = vm
                    .initialize_process_from_code(
                        "/secure/master.c",
                        r#"
                    object recipient; object blamed;
                    void error_handler(mapping e) {
                        recipient = this_interactive();
                        blamed = e["object"];
                        if (recipient) tell_object(recipient, e["error"]);
                    }
                "#,
                    )
                    .await
                    .unwrap()
                    .context
                    .process;
                let body = vm
                    .initialize_process_from_code("/player.c", "")
                    .await
                    .unwrap()
                    .context
                    .process;
                let receiver = vm
                    .initialize_process_from_code(
                        "/worker.c",
                        format!(
                            r#"
                    void answer(string line) {{
                        set_this_player(this_object());
                        {failure}
                    }}
                "#
                        ),
                    )
                    .await
                    .unwrap()
                    .context
                    .process;
                let ptr = FunctionPtrBuilder::default()
                    .owner(Arc::downgrade(&body))
                    .address(FunctionAddress::local(
                        &receiver,
                        receiver
                            .initial_program()
                            .lookup_function("answer")
                            .unwrap()
                            .clone(),
                        &crate::interpreter::stm::TxnHandle::default(),
                    ))
                    .build()
                    .unwrap();
                let input_to = InputTo {
                    ptr: Arc::new(ptr),
                    no_echo: false,
                    mode: InputMode::Line,
                };
                let mut connected = connect(&vm, &body).await;
                let mut session = Session::new();
                Telnet::resolve_input_to(
                    &input_to,
                    "hello",
                    &mut session,
                    &connected.connection,
                    &TaskTemplate::from(vm.global_state.clone()),
                )
                .await;

                assert_eq!(
                    vm.global_state.committed_global(&master, 0u16),
                    LpcRef::from(Arc::downgrade(&body))
                );
                assert_eq!(
                    vm.global_state.committed_global(&master, 1u16),
                    LpcRef::from(Arc::downgrade(&receiver))
                );
                let ConnectionOp::SendMessage(message) = connected.rx.try_recv().unwrap() else {
                    panic!("the handler must send the error to the player");
                };
                assert!(
                    message.contains(if failure.starts_with("throw") {
                        "callback failed"
                    } else {
                        "runtime error: evaluation limit"
                    }),
                    "{message}"
                );
                assert!(connected.rx.try_recv().is_err(), "only one error is sent");
            }
        }
    }

    mod test_string_receivers {
        use super::*;
        use crate::interpreter::process::Process;

        async fn check(vm: &Vm, proc: Arc<Process>) {
            let ptr = FunctionPtrBuilder::default()
                .owner(Arc::downgrade(&proc))
                .address(FunctionAddress::Dynamic("foo".into()))
                .partial_args(thin_vec![Some("/foo/bar".into())])
                .build()
                .unwrap();

            let (connection_tx, _connection_rx) = mpsc::unbounded_channel();

            let mut session = Session::new();

            let addr = "127.0.0.1:12343".to_socket_addrs().unwrap().next().unwrap();
            let connection = Connection::new(addr, connection_tx);
            let input_to = InputTo {
                ptr: Arc::new(ptr),
                no_echo: false,
                mode: InputMode::Line,
            };

            Telnet::resolve_input_to(
                &input_to,
                "hello",
                &mut session,
                &connection,
                &TaskTemplate::from(vm.global_state.clone()),
            )
            .await;

            assert_eq!(
                vm.global_state.committed_global(&proc, 0u16),
                LpcRef::from(165)
            );
            assert!(vm.global_state.is_initialized(&proc));
        }

        #[tokio::test]
        async fn test_preinitialized_string_receiver() {
            let code = indoc! { r#"
            int i = 123;

            void foo() {
                i += 42;
            }
        "# };

            let vm = Vm::new(test_config());

            let r = vm.initialize_process_from_code("/foo/bar.c", code).await;
            let proc = r.unwrap().context.process;

            check(&vm, proc).await;
        }

        #[tokio::test]
        async fn test_noninitialized_string_receiver() {
            let code = indoc! { r#"
            int i = 123;

            void foo() {
                i += 42;
            }
        "# };

            let vm = Vm::new(test_config());

            let proc = vm
                .create_process_from_code("/foo/bar.c", code)
                .await
                .unwrap();

            check(&vm, proc).await;
        }
    }

    mod upvalues {
        use super::*;

        async fn fire_the_stored_pointer(code: &str) -> LpcRef {
            let vm = Vm::new(test_config());
            let r = vm.initialize_process_from_code("/foo/bar.c", code).await;
            let proc = r.unwrap().context.process;
            let LpcRef::Function(ptr) = vm.global_state.committed_global(&proc, 1u16) else {
                panic!("global 1 holds the pointer");
            };
            let (connection_tx, _connection_rx) = mpsc::unbounded_channel();
            let mut session = Session::new();
            let addr = "127.0.0.1:12343".to_socket_addrs().unwrap().next().unwrap();
            let connection = Connection::new(addr, connection_tx);
            let input_to = InputTo {
                ptr,
                no_echo: false,
                mode: InputMode::Line,
            };
            Telnet::resolve_input_to(
                &input_to,
                "hello",
                &mut session,
                &connection,
                &TaskTemplate::from(vm.global_state.clone()),
            )
            .await;
            vm.global_state.committed_global(&proc, 0u16)
        }

        #[tokio::test]
        async fn a_closure_fires_with_its_captures() {
            let code = r##"
                int result;
                function f;
                void create() { int j = 5; f = (: result = j + 1 :); }
            "##;
            assert_eq!(fire_the_stored_pointer(code).await, LpcRef::from(6));
        }

        #[tokio::test]
        async fn a_bound_dynamic_receiver_takes_the_input_after_it() {
            let code = r##"
                string result;
                function f;
                void create() { f = papplyv(&->name(), ({ this_object() })); }
                void name(string s) { result = s + "!"; }
            "##;
            assert_eq!(fire_the_stored_pointer(code).await.to_string(), "hello!");
        }

        #[tokio::test]
        async fn a_static_function_fires_without_the_creators_captures() {
            let code = r##"
                int result;
                function f;
                function g;
                void foo() { int k = 7; function h = (: k :); result = g(); }
                void create() { int j = 5; g = (: j :); f = &foo(); }
            "##;
            assert_eq!(fire_the_stored_pointer(code).await, LpcRef::from(5));
        }
    }

    mod over_a_duplex {
        use std::time::Duration;

        use lpc_rs_core::null_mode::NullMode;
        use lpc_rs_utils::config::{Config, ConfigBuilder};
        use tokio::io::{AsyncReadExt, AsyncWriteExt, DuplexStream};

        use super::*;
        use crate::{
            interpreter::{
                function_type::{
                    function_address::FunctionAddress, function_ptr::FunctionPtrBuilder,
                },
                vm::Vm,
            },
            telnet::{connection::Snapshot, outbox::TRUNCATED},
        };

        const ADDR: &str = "10.0.0.1:4000";

        const IAC: u8 = 255;
        const WILL: u8 = 251;
        const WONT: u8 = 252;
        const DO: u8 = 253;
        const DONT: u8 = 254;
        const ECHO: u8 = 1;
        const SGA: u8 = 3;
        const EOR: u8 = 25;
        const NAWS: u8 = 31;
        const CHARSET: u8 = 42;
        const MSSP: u8 = 70;
        const MXP: u8 = 91;
        const GMCP: u8 = 201;
        const SB: u8 = 250;
        const SE: u8 = 240;
        const GA: u8 = 249;
        const EOR_CMD: u8 = 239;

        /// The loop running on one end of a duplex; the test holds the other.
        struct Wired {
            client: DuplexStream,
            connection: Arc<Connection>,
            vm: Vm,
        }

        /// Spawn the loop and return once it has registered itself and sent
        /// its offers. The client says nothing: login is not gated on it.
        async fn wire() -> Wired {
            wire_with(test_config()).await
        }

        /// `wire`, under the test's own config.
        async fn wire_with(config: Config) -> Wired {
            wire_with_login(config, true).await
        }

        async fn wire_with_login(config: Config, logged_in: bool) -> Wired {
            let vm = Vm::new(config);
            let (mut client, server) = tokio::io::duplex(4096);
            let addr: SocketAddr = ADDR.parse().expect("a literal address");
            tokio::spawn(Telnet::connection_loop(
                server,
                addr,
                TaskTemplate::from(vm.global_state.clone()),
            ));
            let registry = &vm.global_state.registry;
            let connection = within(async {
                loop {
                    if let Some(connection) = registry.get(addr) {
                        break connection;
                    }
                    tokio::time::sleep(Duration::from_millis(5)).await;
                }
            })
            .await;
            assert_eq!(
                read_n(&mut client, 21).await,
                [
                    IAC, DO, NAWS, IAC, WILL, CHARSET, IAC, WILL, GMCP, IAC, WILL, MXP, IAC, WILL,
                    EOR, IAC, WILL, MSSP, IAC, DO, 24
                ]
            );
            if logged_in {
                connection.set_logged_in();
            }
            Wired {
                client,
                connection,
                vm,
            }
        }

        async fn read_n(client: &mut DuplexStream, n: usize) -> Vec<u8> {
            let mut buf = vec![0; n];
            within(client.read_exact(&mut buf)).await.unwrap();
            buf
        }

        async fn within<F: std::future::Future>(f: F) -> F::Output {
            tokio::time::timeout(Duration::from_secs(2), f)
                .await
                .expect("the loop answers within two seconds")
        }

        /// Poll `probe` until it holds, within the timeout.
        async fn eventually<F: Fn() -> bool>(probe: F) {
            within(async {
                while !probe() {
                    tokio::time::sleep(Duration::from_millis(5)).await;
                }
            })
            .await
        }

        #[tokio::test]
        async fn a_new_connection_registers_and_asks_for_its_login() {
            let mut w = wire().await;
            let addr: SocketAddr = ADDR.parse().unwrap();
            assert_eq!(w.connection.address, addr);
            assert_eq!(w.vm.global_state.registry.len(), 1);
            assert!(
                matches!(w.vm.next_op(), Some(VmOp::InitiateLogin(c)) if c.address == addr),
                "the loop asks the VM for its login"
            );
        }

        #[tokio::test]
        async fn input_waits_for_logon_to_finish_registering_its_callback() {
            let mut w = wire_with_login(test_config(), false).await;
            let process = bind(
                &w,
                r#"
                    string process_input(string line) { write_socket("command\n"); return line; }
                    void heard(string line) { write_socket("heard:" + line + "\n"); }
                    void arm() { input_to(heard); }
                "#,
            )
            .await;
            w.vm.global_state
                .attach(w.connection.clone(), process.clone())
                .await;
            w.connection
                .send(ConnectionOp::SendMessage("Name: ".into()))
                .unwrap();
            assert_eq!(read_n(&mut w.client, 6).await, b"Name: ");
            w.client.write_all(b"alice\r\n").await.unwrap();
            let mut byte = [0];
            assert!(
                tokio::time::timeout(Duration::from_millis(50), w.client.read(&mut byte))
                    .await
                    .is_err(),
                "input was dispatched before logon finished"
            );

            let template = TaskTemplate::from(w.vm.global_state.clone());
            template.set_this_player(Some(process.clone()));
            apply_function_by_name("arm", &[], process, template, Some(5_000))
                .await
                .unwrap()
                .unwrap();
            w.connection.set_logged_in();
            w.connection.send(ConnectionOp::PromptCycle).unwrap();
            let mut expected = vec![IAC, GA];
            expected.extend(b"heard:alice\r\n");
            assert_eq!(read_n(&mut w.client, expected.len()).await, expected);
        }

        #[tokio::test]
        async fn the_snapshot_follows_the_wire() {
            let mut w = wire().await;
            assert_eq!(*w.connection.snapshot(), Snapshot::default());
            w.client
                .write_all(&[IAC, DO, GMCP, IAC, 250, NAWS, 0, 100, 0, 40, IAC, 240])
                .await
                .unwrap();
            eventually(|| w.connection.snapshot().cols == 100).await;
            let snapshot = w.connection.snapshot();
            assert_eq!(
                (snapshot.rows, snapshot.gmcp, snapshot.mxp),
                (40, true, false)
            );
        }

        #[tokio::test]
        async fn a_send_message_reaches_the_client() {
            let mut w = wire().await;
            w.connection
                .send(ConnectionOp::SendMessage("hi\n".into()))
                .unwrap();
            assert_eq!(read_n(&mut w.client, 4).await, b"hi\r\n");
        }

        #[tokio::test]
        async fn a_charset_do_is_answered_with_our_request() {
            let mut w = wire().await;
            w.client.write_all(&[IAC, DO, CHARSET]).await.unwrap();
            let mut expected = vec![IAC, 250, CHARSET, 1, b' '];
            expected.extend(b"UTF-8");
            expected.extend([IAC, 240]);
            assert_eq!(read_n(&mut w.client, expected.len()).await, expected);
        }

        #[tokio::test]
        async fn input_to_turns_echo_off_and_on_around_the_line() {
            let mut w = wire().await;
            let code = "int i = 123;\nvoid foo() { i += 42; }";
            let r = w.vm.initialize_process_from_code("/foo/bar.c", code).await;
            let proc = r.unwrap().context.process;
            let func = proc
                .initial_program()
                .lookup_function("foo")
                .unwrap()
                .clone();
            let ptr = FunctionPtrBuilder::default()
                .address(FunctionAddress::local(
                    &proc,
                    func,
                    &crate::interpreter::stm::TxnHandle::default(),
                ))
                .build()
                .unwrap();
            w.connection.set_body(Some(proc.clone()));

            w.connection
                .send(ConnectionOp::InputTo(InputTo {
                    ptr: Arc::new(ptr),
                    no_echo: true,
                    mode: InputMode::Line,
                }))
                .unwrap();
            assert_eq!(read_n(&mut w.client, 3).await, [IAC, WILL, ECHO]);
            // A real client acks WILL ECHO with DO ECHO; without it EchoOn
            // queues its WONT and sends nothing.
            w.client.write_all(&[IAC, DO, ECHO]).await.unwrap();

            w.client.write_all(b"hello\r\n").await.unwrap();
            assert_eq!(read_n(&mut w.client, 3).await, [IAC, WONT, ECHO]);

            // The loop handles one op at a time, so this message arrives only
            // after the pointer has fired and committed.
            w.connection
                .send(ConnectionOp::SendMessage("done\n".into()))
                .unwrap();
            assert_eq!(read_n(&mut w.client, 6).await, b"done\r\n");
            assert_eq!(
                w.vm.global_state.committed_global(&proc, 0u16),
                LpcRef::from(165)
            );
        }

        async fn input_wire(mode: NullMode) -> (Wired, Arc<crate::interpreter::process::Process>) {
            let w = wire_with(
                crate::test_config_builder!()
                    .null_mode(mode)
                    .build()
                    .unwrap(),
            )
            .await;
            let process = w.vm.initialize_process_from_code("/input.c", r#"
                void first(string line) { write_socket("first:" + line + "\n"); }
                void second(string line) { write_socket("second:" + line + "\n"); }
                int arm(int use_second, int hidden) { return input_to(use_second ? second : first, hidden); }
            "#).await.unwrap().context.process;
            w.vm.global_state
                .attach(w.connection.clone(), process.clone())
                .await;
            (w, process)
        }

        async fn arm_input(
            w: &Wired,
            process: &Arc<crate::interpreter::process::Process>,
            second: bool,
            hidden: bool,
        ) {
            let template = TaskTemplate::from(w.vm.global_state.clone());
            template.set_this_player(Some(process.clone()));
            let result = apply_function_by_name(
                "arm",
                &[
                    LpcRef::from(i64::from(second)),
                    LpcRef::from(i64::from(hidden)),
                ],
                process.clone(),
                template,
                Some(5_000),
            )
            .await
            .unwrap()
            .unwrap();
            assert_eq!(result, LpcRef::from(1));
        }

        async fn acknowledge_hidden_input(w: &mut Wired) {
            // The refused option confirms the preceding echo acknowledgment was processed.
            w.client
                .write_all(&[IAC, DO, ECHO, IAC, DO, 200])
                .await
                .unwrap();
            assert_eq!(read_n(&mut w.client, 3).await, [IAC, WONT, 200]);
        }

        async fn snoop_wire(
            w: &Wired,
            target: &Arc<crate::interpreter::process::Process>,
        ) -> Arc<crate::interpreter::process::Process> {
            w.vm.initialize_process_from_code(
                "/secure/master.c",
                "int valid_snoop(object c, object o, object t, string op, string p) { return 1; }",
            )
            .await
            .unwrap();
            let observer = w.vm.initialize_process_from_code("/observer.c", r#"
                string text = "";
                void receive_snoop(string s, object target, string direction) { text += direction + ":" + s; }
                void start(object t) { snoop(this_object(), t); }
            "#).await.unwrap().context.process;
            apply_function_by_name(
                "start",
                &[Arc::downgrade(target).into()],
                observer.clone(),
                TaskTemplate::from(w.vm.global_state.clone()),
                Some(5000),
            )
            .await
            .unwrap()
            .unwrap();
            w.connection
                .send(ConnectionOp::SendMessage("ready\n".into()))
                .unwrap();
            observer
        }

        #[tokio::test]
        async fn snoop_wire_observes_decoded_text_and_suppresses_hidden_input_even_if_echo_is_refused()
         {
            let (mut w, target) = input_wire(NullMode::Distinct).await;
            let observer = snoop_wire(&w, &target).await;
            assert_eq!(read_n(&mut w.client, 7).await, b"ready\r\n");
            arm_input(&w, &target, false, false).await;
            eventually(|| w.connection.awaits_input()).await;
            w.client.write_all("hé\r\n".as_bytes()).await.unwrap();
            assert_eq!(read_n(&mut w.client, 11).await, "first:hé\r\n".as_bytes());
            eventually(|| {
                w.vm.global_state
                    .committed_global(&observer, 0u16)
                    .to_string()
                    == "output:ready\ninput:hé\noutput:first:hé\n"
            })
            .await;
            arm_input(&w, &target, true, true).await;
            assert_eq!(read_n(&mut w.client, 3).await, [IAC, WILL, ECHO]);
            w.client.write_all(&[IAC, DONT, ECHO]).await.unwrap();
            w.client.write_all(b"secret\r\n").await.unwrap();
            assert_eq!(read_n(&mut w.client, 15).await, b"second:secret\r\n");
            eventually(|| {
                w.vm.global_state
                    .committed_global(&observer, 0u16)
                    .to_string()
                    .ends_with("output:second:secret\n")
            })
            .await;
            assert_eq!(
                w.vm.global_state
                    .committed_global(&observer, 0u16)
                    .to_string(),
                "output:ready\ninput:hé\noutput:first:hé\noutput:second:secret\n"
            );
        }

        #[tokio::test]
        async fn snoop_wire_includes_prompts_and_excludes_protocol_operations() {
            let (mut w, target) = input_wire(NullMode::Zero).await;
            let observer = snoop_wire(&w, &target).await;
            assert_eq!(read_n(&mut w.client, 7).await, b"ready\r\n");
            for op in [
                ConnectionOp::Gmcp {
                    package: "Test".into(),
                    payload: "hidden".into(),
                },
                ConnectionOp::Mxp("hidden".into()),
                ConnectionOp::Prompt("prompt> ".into()),
                ConnectionOp::SendMessage("done\n".into()),
            ] {
                w.connection.send(op).unwrap();
            }
            eventually(|| {
                w.vm.global_state
                    .committed_global(&observer, 0u16)
                    .to_string()
                    .ends_with("output:done\n")
            })
            .await;
            assert_eq!(
                w.vm.global_state
                    .committed_global(&observer, 0u16)
                    .to_string(),
                "output:ready\noutput:prompt> output:done\n"
            );
        }

        #[tokio::test]
        async fn snoop_output_tracks_truncation_and_bypasses_catch_tell_only_for_socket_writes() {
            let (mut w, target) = input_wire(NullMode::Distinct).await;
            let observer = snoop_wire(&w, &target).await;
            assert_eq!(read_n(&mut w.client, 7).await, b"ready\r\n");
            let mut session = Session::new();
            let mut discard = bytes::BytesMut::new();
            session.drain_output(&mut discard);
            let mut outbox = Outbox::new(w.connection.clone(), 3);
            outbox.send(&mut session, Op::Text("abc"));
            outbox.fill_from(&mut session);
            outbox.send(&mut session, Op::Text("dropped"));
            let expected = format!("output:ready\noutput:abcoutput:{TRUNCATED}");
            eventually(|| {
                w.vm.global_state
                    .committed_global(&observer, 0u16)
                    .to_string()
                    == expected
            })
            .await;
            assert!(!outbox.pending().windows(7).any(|s| s == b"dropped"));

            let other =
                w.vm.initialize_process_from_code(
                    "/intercept.c",
                    r#"
                void catch_tell(string text) {}
                void send() { tell_object(this_object(), "intercepted"); write_socket("direct\n"); }
            "#,
                )
                .await
                .unwrap()
                .context
                .process;
            w.vm.global_state
                .attach(w.connection.clone(), other.clone())
                .await;
            // Moving the connection retired the observer’s previous registration.
            let template = TaskTemplate::from(w.vm.global_state.clone());
            apply_function_by_name(
                "start",
                &[Arc::downgrade(&other).into()],
                observer.clone(),
                template.clone(),
                Some(5000),
            )
            .await
            .unwrap()
            .unwrap();
            apply_function_by_name("send", &[], other, template, Some(5000))
                .await
                .unwrap()
                .unwrap();
            eventually(|| {
                w.vm.global_state
                    .committed_global(&observer, 0u16)
                    .to_string()
                    .ends_with("output:direct\n")
            })
            .await;
            assert_eq!(
                w.vm.global_state
                    .committed_global(&observer, 0u16)
                    .to_string(),
                expected + "output:direct\n"
            );
        }

        #[tokio::test]
        async fn input_to_replacement_restores_acknowledged_echo() {
            for mode in [NullMode::Zero, NullMode::Distinct] {
                let (mut w, process) = input_wire(mode).await;
                arm_input(&w, &process, false, true).await;
                assert_eq!(read_n(&mut w.client, 3).await, [IAC, WILL, ECHO]);
                acknowledge_hidden_input(&mut w).await;

                arm_input(&w, &process, true, false).await;
                assert_eq!(read_n(&mut w.client, 3).await, [IAC, WONT, ECHO]);
                w.client.write_all(&[IAC, DONT, ECHO]).await.unwrap();
                w.client.write_all(b"line\r\n").await.unwrap();
                assert_eq!(read_n(&mut w.client, 13).await, b"second:line\r\n");
            }
        }

        #[tokio::test]
        async fn input_to_replacement_restores_echo_after_pending_acknowledgment() {
            for mode in [NullMode::Zero, NullMode::Distinct] {
                let (mut w, process) = input_wire(mode).await;
                arm_input(&w, &process, false, true).await;
                assert_eq!(read_n(&mut w.client, 3).await, [IAC, WILL, ECHO]);
                arm_input(&w, &process, true, false).await;
                w.connection
                    .send(ConnectionOp::SendMessage("replaced\n".into()))
                    .unwrap();
                assert_eq!(read_n(&mut w.client, 10).await, b"replaced\r\n");

                w.client.write_all(&[IAC, DO, ECHO]).await.unwrap();
                assert_eq!(read_n(&mut w.client, 3).await, [IAC, WONT, ECHO]);
                w.client.write_all(&[IAC, DONT, ECHO]).await.unwrap();
                w.client.write_all(b"line\r\n").await.unwrap();
                assert_eq!(read_n(&mut w.client, 13).await, b"second:line\r\n");
            }
        }

        #[tokio::test]
        async fn input_to_replacement_can_hide_input_without_repeating_negotiation() {
            for mode in [NullMode::Zero, NullMode::Distinct] {
                let (mut w, process) = input_wire(mode).await;
                arm_input(&w, &process, false, false).await;
                arm_input(&w, &process, true, true).await;
                assert_eq!(read_n(&mut w.client, 3).await, [IAC, WILL, ECHO]);
                acknowledge_hidden_input(&mut w).await;

                arm_input(&w, &process, true, true).await;
                w.connection
                    .send(ConnectionOp::SendMessage("replaced\n".into()))
                    .unwrap();
                assert_eq!(read_n(&mut w.client, 10).await, b"replaced\r\n");
                w.client.write_all(b"line\r\n").await.unwrap();
                assert_eq!(read_n(&mut w.client, 13).await, b"second:line\r\n");
                assert_eq!(read_n(&mut w.client, 3).await, [IAC, WONT, ECHO]);
            }
        }

        async fn character_wire(
            mode: NullMode,
            code: &str,
        ) -> (Wired, Arc<crate::interpreter::process::Process>) {
            let w = wire_with(
                crate::test_config_builder!()
                    .null_mode(mode)
                    .build()
                    .unwrap(),
            )
            .await;
            let process =
                w.vm.initialize_process_from_code("/character.c", code)
                    .await
                    .unwrap()
                    .context
                    .process;
            w.vm.global_state
                .attach(w.connection.clone(), process.clone())
                .await;
            let template = TaskTemplate::from(w.vm.global_state.clone());
            template.set_this_player(Some(process.clone()));
            assert_eq!(
                apply_function_by_name("arm", &[], process.clone(), template, Some(5_000))
                    .await
                    .unwrap()
                    .unwrap(),
                LpcRef::from(1)
            );
            (w, process)
        }

        async fn acknowledge_character_input(w: &mut Wired, hidden: bool) {
            assert_eq!(read_n(&mut w.client, 3).await, [IAC, WILL, SGA]);
            if hidden {
                assert_eq!(read_n(&mut w.client, 3).await, [IAC, WILL, ECHO]);
                w.client.write_all(&[IAC, DO, ECHO]).await.unwrap();
            }
            w.client
                .write_all(&[IAC, DO, SGA, IAC, DO, 200])
                .await
                .unwrap();
            assert_eq!(read_n(&mut w.client, 3).await, [IAC, WONT, 200]);
        }

        #[tokio::test]
        async fn snoop_character_input_has_no_added_newline_and_hidden_characters_are_excluded() {
            for hidden in [false, true] {
                let code = format!(
                    r#"
                    void key(string c) {{ write_socket("done\n"); }}
                    int arm() {{ return get_char(key, {}); }}
                "#,
                    i32::from(hidden)
                );
                let (mut w, target) = character_wire(NullMode::Distinct, &code).await;
                acknowledge_character_input(&mut w, hidden).await;
                let observer = snoop_wire(&w, &target).await;
                assert_eq!(read_n(&mut w.client, 7).await, b"ready\r\n");
                w.client.write_all("🦀".as_bytes()).await.unwrap();
                eventually(|| {
                    w.vm.global_state
                        .committed_global(&observer, 0u16)
                        .to_string()
                        .ends_with("output:done\n")
                })
                .await;
                let expected = if hidden {
                    "output:ready\noutput:done\n"
                } else {
                    "output:ready\ninput:🦀output:done\n"
                };
                assert_eq!(
                    w.vm.global_state
                        .committed_global(&observer, 0u16)
                        .to_string(),
                    expected
                );
            }
        }

        #[tokio::test]
        async fn get_char_delivers_split_unicode_without_a_newline_then_restores_lines() {
            for mode in [NullMode::Zero, NullMode::Distinct] {
                let (mut w, process) = character_wire(
                    mode,
                    r#"
                    string heard;
                    private void key(string c) {
                        heard = c;
                        if (origin() != "driver" || this_player() != this_object()
                            || previous_object() != this_object()) throw("wrong context");
                        write_socket("[" + c + "]");
                    }
                    int arm() { function register = get_char; return register("key"); }
                "#,
                )
                .await;
                acknowledge_character_input(&mut w, false).await;
                let bytes = "🦀".as_bytes();
                for byte in &bytes[..3] {
                    w.client.write_all(&[*byte, IAC, DO, 200]).await.unwrap();
                    assert_eq!(read_n(&mut w.client, 3).await, [IAC, WONT, 200]);
                    assert!(w.connection.awaits_input());
                }
                w.client.write_all(&bytes[3..]).await.unwrap();
                assert_eq!(read_n(&mut w.client, 6).await, "[🦀]".as_bytes());
                assert_eq!(read_n(&mut w.client, 3).await, [IAC, WONT, SGA]);
                assert!(!w.connection.awaits_input());
                assert_eq!(
                    w.vm.global_state.committed_global(&process, 0u16),
                    LpcRef::from("🦀")
                );
            }
        }

        #[tokio::test]
        async fn get_char_rearms_hidden_input_without_mode_or_echo_churn() {
            for mode in [NullMode::Zero, NullMode::Distinct] {
                let (mut w, _) = character_wire(
                    mode,
                    r#"
                    int remaining = 3;
                    void key(string c) {
                        write_socket("[" + c + "]");
                        if (--remaining) get_char(key, 1);
                    }
                    int arm() { return get_char(key, 1); }
                    string write_prompt() { return "> "; }
                "#,
                )
                .await;
                acknowledge_character_input(&mut w, true).await;
                w.client.write_all("aé!".as_bytes()).await.unwrap();
                let mut expected = "[a][é][!]".as_bytes().to_vec();
                expected.extend([IAC, WONT, SGA, IAC, WONT, ECHO]);
                expected.extend(b"> ");
                expected.extend([IAC, GA]);
                assert_eq!(read_n(&mut w.client, expected.len()).await, expected);
                assert!(!w.connection.awaits_input());
            }
        }

        #[tokio::test]
        async fn get_char_and_input_to_can_alternate_within_one_read() {
            for mode in [NullMode::Zero, NullMode::Distinct] {
                let (mut w, _) = character_wire(
                    mode,
                    r#"
                    void key(string c) { write_socket("key:" + c + "\n"); input_to(line); }
                    void line(string text) { write_socket("line:" + text + "\n"); get_char(last); }
                    void last(string c) { write_socket("last:" + c + "\n"); }
                    int arm() { return get_char(key); }
                "#,
                )
                .await;
                acknowledge_character_input(&mut w, false).await;
                w.client.write_all("yrest\r\né".as_bytes()).await.unwrap();
                let mut expected = b"key:y\r\n".to_vec();
                expected.extend([IAC, WONT, SGA, IAC, GA]);
                expected.extend(b"line:rest\r\n");
                expected.extend([IAC, GA]);
                expected.extend("last:é\r\n".as_bytes());
                assert_eq!(read_n(&mut w.client, expected.len()).await, expected);
                assert!(!w.connection.awaits_input());
                w.client
                    .write_all(&[IAC, DONT, SGA, IAC, DO, 200])
                    .await
                    .unwrap();
                assert_eq!(read_n(&mut w.client, 3).await, [IAC, WONT, 200]);
            }
        }

        #[tokio::test]
        async fn get_char_consumes_already_buffered_line_data_when_registered() {
            for mode in [NullMode::Zero, NullMode::Distinct] {
                let mut w = wire_with(
                    crate::test_config_builder!()
                        .null_mode(mode)
                        .build()
                        .unwrap(),
                )
                .await;
                w.client.write_all(b"x").await.unwrap();
                w.client.write_all(&[IAC, DO, 200]).await.unwrap();
                assert_eq!(read_n(&mut w.client, 3).await, [IAC, WONT, 200]);
                let process = bind(
                    &w,
                    r#"
                    void key(string c) { write_socket("key:" + c); }
                    int arm() { return get_char(key); }
                "#,
                )
                .await;
                w.vm.global_state
                    .attach(w.connection.clone(), process.clone())
                    .await;
                let template = TaskTemplate::from(w.vm.global_state.clone());
                template.set_this_player(Some(process.clone()));
                apply_function_by_name("arm", &[], process, template, Some(5_000))
                    .await
                    .unwrap()
                    .unwrap();
                assert_eq!(read_n(&mut w.client, 3).await, [IAC, WILL, SGA]);
                assert_eq!(read_n(&mut w.client, 5).await, b"key:x");
            }
        }

        #[tokio::test]
        async fn get_char_accepts_controls_and_keeps_cr_padding_out_of_line_input() {
            for mode in [NullMode::Zero, NullMode::Distinct] {
                let (mut w, _) = character_wire(
                    mode,
                    r#"
                    void key(string c) {
                        if (c == "\r") input_to(line);
                        else get_char(key);
                        write_socket("K");
                    }
                    void line(string text) { write_socket("[" + text + "]"); }
                    int arm() { return get_char(key); }
                "#,
                )
                .await;
                acknowledge_character_input(&mut w, false).await;
                w.client
                    .write_all(b"\x1b[A\x08\x7f\t\0\r\nnext\r\n")
                    .await
                    .unwrap();
                let mut expected = b"KKKKKKK".to_vec();
                expected.extend([IAC, WONT, SGA, b'K', IAC, GA]);
                expected.extend(b"[next]");
                assert_eq!(read_n(&mut w.client, expected.len()).await, expected);
            }
        }

        #[tokio::test]
        async fn a_failed_character_callback_restores_mode_echo_and_prompt() {
            for mode in [NullMode::Zero, NullMode::Distinct] {
                let (mut w, process) = character_wire(
                    mode,
                    r#"
                    int state;
                    void key(string c) { state = 1; get_char(key, 1); throw("failed key"); }
                    int arm() { return get_char(key, 1); }
                    string write_prompt() { return "> "; }
                "#,
                )
                .await;
                let master =
                    w.vm.initialize_process_from_code(
                        "/secure/master.c",
                        r#"
                    string error;
                    void error_handler(mapping info) { error = info["error"]; }
                "#,
                    )
                    .await
                    .unwrap()
                    .context
                    .process;
                acknowledge_character_input(&mut w, true).await;
                w.client.write_all(b"x").await.unwrap();
                let mut expected = vec![IAC, WONT, SGA, IAC, WONT, ECHO];
                expected.extend(b"> ");
                expected.extend([IAC, GA]);
                assert_eq!(read_n(&mut w.client, expected.len()).await, expected);
                assert!(
                    w.vm.global_state
                        .committed_global(&master, 0u16)
                        .to_string()
                        .contains("failed key")
                );
                assert!(!w.connection.awaits_input());
                assert_eq!(
                    w.vm.global_state.committed_global(&process, 0u16),
                    LpcRef::from(0)
                );
            }
        }

        #[tokio::test]
        async fn a_pending_character_callback_is_cleared_on_disconnect() {
            let (w, _) = character_wire(
                NullMode::Distinct,
                r#"
                void key(string c) { throw("must not run"); }
                int arm() { return get_char(key); }
            "#,
            )
            .await;
            drop(w.client);
            eventually(|| w.vm.global_state.registry.is_empty()).await;
            assert!(w.connection.is_dead());
            assert!(!w.connection.awaits_input());
            assert!(w.connection.body().is_none());
        }

        #[tokio::test]
        async fn refusing_hidden_character_input_does_not_restart_negotiation() {
            let (mut w, _) = character_wire(
                NullMode::Distinct,
                r#"
                void key(string c) { write_socket(c); }
                int arm() { return get_char(key, 1); }
            "#,
            )
            .await;
            assert_eq!(
                read_n(&mut w.client, 6).await,
                [IAC, WILL, SGA, IAC, WILL, ECHO]
            );
            w.client
                .write_all(&[IAC, DONT, SGA, IAC, DONT, ECHO, IAC, DO, 200])
                .await
                .unwrap();
            assert_eq!(read_n(&mut w.client, 3).await, [IAC, WONT, 200]);
            w.client.write_all(b"x").await.unwrap();
            assert_eq!(read_n(&mut w.client, 1).await, b"x");
        }

        #[tokio::test]
        async fn the_last_input_registration_wins_and_remaining_text_becomes_a_command() {
            for mode in [NullMode::Zero, NullMode::Distinct] {
                let (mut w, _) = character_wire(
                    mode,
                    r#"
                    void wrong(string text) { write_socket("wrong"); }
                    void key(string prefix, string c) { write_socket(prefix + c); }
                    int process_input(string text) { write_socket("command:" + text); return 1; }
                    int arm() {
                        get_char(wrong);
                        input_to(wrong);
                        return get_char(&key("bound:"));
                    }
                "#,
                )
                .await;
                acknowledge_character_input(&mut w, false).await;
                w.client.write_all(b"xrest\r\n").await.unwrap();
                let mut expected = b"bound:x".to_vec();
                expected.extend([IAC, WONT, SGA]);
                expected.extend(b"command:rest");
                assert_eq!(read_n(&mut w.client, expected.len()).await, expected);
            }
        }

        #[tokio::test]
        async fn a_dead_character_receiver_cancels_and_line_input_resumes() {
            for mode in [NullMode::Zero, NullMode::Distinct] {
                let (mut w, process) = character_wire(
                    mode,
                    r#"
                    void key(string c) { throw("must not run"); }
                    int process_input(string text) { write_socket("command:" + text); return 1; }
                    int arm() { return get_char(key, 1); }
                "#,
                )
                .await;
                w.vm.initialize_process_from_code(
                    "/secure/master.c",
                    r#"
                    int valid_destruct() { return 1; }
                    void error_handler(mapping info) {}
                "#,
                )
                .await
                .unwrap();
                acknowledge_character_input(&mut w, true).await;
                let receiver =
                    w.vm.initialize_process_from_code(
                        "/receiver.c",
                        r#"
                    void key(string c) { throw("must not run"); }
                    function callback() { return key; }
                    void remove() { destruct(this_object()); }
                "#,
                    )
                    .await
                    .unwrap()
                    .context
                    .process;
                let template = TaskTemplate::from(w.vm.global_state.clone());
                let ptr = apply_function_by_name(
                    "callback",
                    &[],
                    receiver.clone(),
                    template.clone(),
                    Some(5_000),
                )
                .await
                .unwrap()
                .unwrap();
                let LpcRef::Function(ptr) = ptr else {
                    panic!("callback pointer");
                };
                w.connection
                    .send(ConnectionOp::InputTo(InputTo {
                        ptr,
                        no_echo: true,
                        mode: InputMode::Character,
                    }))
                    .unwrap();
                w.connection
                    .send(ConnectionOp::SendMessage("ready".into()))
                    .unwrap();
                assert_eq!(read_n(&mut w.client, 5).await, b"ready");
                apply_function_by_name("remove", &[], receiver, template, Some(5_000))
                    .await
                    .unwrap()
                    .unwrap();
                w.client.write_all(b"xrest\r\n").await.unwrap();
                let mut expected = b"Canceled.\r\n".to_vec();
                expected.extend([IAC, WONT, SGA, IAC, WONT, ECHO]);
                expected.extend(b"command:rest");
                assert_eq!(read_n(&mut w.client, expected.len()).await, expected);
                assert!(Arc::ptr_eq(&w.connection.body().unwrap(), &process));
            }
        }

        #[tokio::test]
        async fn close_sends_what_was_queued_first() {
            let mut w = wire().await;
            w.connection
                .send(ConnectionOp::SendMessage("bye\n".into()))
                .unwrap();
            w.connection.send(ConnectionOp::Close).unwrap();
            assert_eq!(read_n(&mut w.client, 5).await, b"bye\r\n");
            let mut rest = [0u8; 8];
            assert_eq!(
                within(w.client.read(&mut rest)).await.unwrap(),
                0,
                "EOF after Close"
            );
            eventually(|| w.vm.global_state.registry.is_empty()).await;
        }

        #[tokio::test]
        async fn a_client_that_hangs_up_leaves_the_registry() {
            let w = wire().await;
            drop(w.client);
            eventually(|| w.vm.global_state.registry.is_empty()).await;
            assert!(w.connection.is_dead());
        }

        #[tokio::test]
        async fn a_gmcp_op_goes_out_once_gmcp_is_on() {
            let mut w = wire().await;
            w.client.write_all(&[IAC, DO, GMCP]).await.unwrap();
            eventually(|| w.connection.snapshot().gmcp).await;
            w.connection
                .send(ConnectionOp::Gmcp {
                    package: "Char.Vitals".into(),
                    payload: "{}".into(),
                })
                .unwrap();
            let mut expected = vec![IAC, SB, GMCP];
            expected.extend(b"Char.Vitals {}");
            expected.extend([IAC, SE]);
            assert_eq!(read_n(&mut w.client, expected.len()).await, expected);
        }

        #[tokio::test]
        async fn a_gmcp_op_is_dropped_while_gmcp_is_off() {
            let mut w = wire().await;
            w.connection
                .send(ConnectionOp::Gmcp {
                    package: "Char.Vitals".into(),
                    payload: "{}".into(),
                })
                .unwrap();
            w.connection
                .send(ConnectionOp::SendMessage("z\n".into()))
                .unwrap();
            assert_eq!(read_n(&mut w.client, 3).await, b"z\r\n");
        }

        #[tokio::test]
        async fn mxp_markup_is_framed_while_text_stays_literal() {
            let mut w = wire().await;
            w.client.write_all(&[IAC, DO, MXP]).await.unwrap();
            let mut expected = vec![IAC, SB, MXP, IAC, SE];
            expected.extend_from_slice(b"\x1b[7z");
            assert_eq!(read_n(&mut w.client, expected.len()).await, expected);
            w.connection
                .send(ConnectionOp::SendMessage("<b>\n".into()))
                .unwrap();
            assert_eq!(read_n(&mut w.client, 5).await, b"<b>\r\n");
            w.connection
                .send(ConnectionOp::Mxp("<b>x</b>".into()))
                .unwrap();
            assert_eq!(read_n(&mut w.client, 16).await, b"\x1b[1z<b>x</b>\x1b[7z");
        }

        #[tokio::test]
        async fn a_prompt_ends_with_the_negotiated_mark() {
            let mut w = wire().await;
            w.connection
                .send(ConnectionOp::Prompt("> ".into()))
                .unwrap();
            assert_eq!(read_n(&mut w.client, 4).await, [b'>', b' ', IAC, GA]);
            w.client.write_all(&[IAC, DO, EOR]).await.unwrap();
            eventually(|| w.connection.snapshot().eor).await;
            w.connection
                .send(ConnectionOp::Prompt("> ".into()))
                .unwrap();
            assert_eq!(read_n(&mut w.client, 4).await, [b'>', b' ', IAC, EOR_CMD]);
        }

        #[tokio::test]
        async fn attached_is_quiet_on_the_wire() {
            let mut w = wire().await;
            w.connection.send(ConnectionOp::Attached).unwrap();
            w.connection
                .send(ConnectionOp::SendMessage("z\n".into()))
                .unwrap();
            assert_eq!(read_n(&mut w.client, 3).await, b"z\r\n");
        }

        /// A body bound to the loop's connection, initialized from `code`.
        async fn bind(w: &Wired, code: &str) -> Arc<crate::interpreter::process::Process> {
            let proc =
                w.vm.initialize_process_from_code("/body.c", code)
                    .await
                    .unwrap()
                    .context
                    .process;
            w.connection.set_body(Some(proc.clone()));
            proc
        }

        fn gmcp_frame(text: &str) -> Vec<u8> {
            let mut frame = vec![IAC, SB, GMCP];
            frame.extend(text.as_bytes());
            frame.extend([IAC, SE]);
            frame
        }

        const NAWS_100_40: [u8; 9] = [IAC, SB, NAWS, 0, 100, 0, 40, IAC, SE];

        #[tokio::test]
        async fn a_gmcp_message_is_applied_on_the_body() {
            let mut w = wire().await;
            let proc = bind(
                &w,
                "string package; string payload;\nvoid gmcp(string p, string j) { package = p; payload = j; }",
            )
            .await;
            w.client.write_all(&[IAC, DO, GMCP]).await.unwrap();
            w.client
                .write_all(&gmcp_frame("Core.Hello {\"client\":\"t\"}"))
                .await
                .unwrap();
            eventually(|| w.vm.global_state.committed_global(&proc, 0u16) != LpcRef::from(0)).await;
            assert_eq!(
                w.vm.global_state.committed_global(&proc, 0u16).to_string(),
                "Core.Hello"
            );
            assert_eq!(
                w.vm.global_state.committed_global(&proc, 1u16).to_string(),
                "{\"client\":\"t\"}"
            );
        }

        #[tokio::test]
        async fn naws_is_applied_as_window_size() {
            let mut w = wire().await;
            let proc = bind(
                &w,
                "int c; int r;\nvoid window_size(int cols, int rows) { c = cols; r = rows; }",
            )
            .await;
            w.client.write_all(&NAWS_100_40).await.unwrap();
            eventually(|| w.vm.global_state.committed_global(&proc, 0u16) == LpcRef::from(100))
                .await;
            assert_eq!(
                w.vm.global_state.committed_global(&proc, 1u16),
                LpcRef::from(40)
            );
        }

        #[tokio::test]
        async fn a_size_reported_before_the_body_is_replayed_at_attach() {
            let mut w = wire().await;
            w.client.write_all(&NAWS_100_40).await.unwrap();
            eventually(|| w.connection.snapshot().cols == 100).await;
            let proc = bind(
                &w,
                "int calls; int c;\nvoid window_size(int cols, int rows) { calls += 1; c = cols; }",
            )
            .await;
            w.connection.send(ConnectionOp::Attached).unwrap();
            eventually(|| w.vm.global_state.committed_global(&proc, 0u16) == LpcRef::from(1)).await;
            assert_eq!(
                w.vm.global_state.committed_global(&proc, 1u16),
                LpcRef::from(100)
            );
        }

        #[tokio::test]
        async fn attach_without_a_size_applies_nothing() {
            let mut w = wire().await;
            let proc = bind(
                &w,
                "int calls;\nvoid window_size(int cols, int rows) { calls += 1; }",
            )
            .await;
            w.connection.send(ConnectionOp::Attached).unwrap();
            w.connection
                .send(ConnectionOp::SendMessage("z\n".into()))
                .unwrap();
            assert_eq!(read_n(&mut w.client, 3).await, b"z\r\n");
            assert_eq!(
                w.vm.global_state.committed_global(&proc, 0u16),
                LpcRef::from(0)
            );
        }

        #[tokio::test]
        async fn an_editor_opened_by_gmcp_or_a_command_emits_one_prompt_after_its_banner() {
            let mut w = wire().await;
            let proc = bind(
                &w,
                r#"
                void gmcp(string p, string j) { ed(); }
                int process_input(string line) { ed(); return 1; }
                string write_prompt() { return "> "; }
            "#,
            )
            .await;
            w.vm.global_state.attach(w.connection.clone(), proc).await;

            w.client.write_all(&[IAC, DO, GMCP]).await.unwrap();
            w.client.write_all(&gmcp_frame("Core.Ping")).await.unwrap();
            let mut opened = b"[No file]\r\n:".to_vec();
            opened.extend([IAC, GA]);
            let mut normal = b"> ".to_vec();
            normal.extend([IAC, GA]);
            assert_eq!(read_n(&mut w.client, opened.len()).await, opened);
            w.client.write_all(b"q\r\n").await.unwrap();
            assert_eq!(read_n(&mut w.client, normal.len()).await, normal);

            w.client.write_all(b"edit\r\n").await.unwrap();
            assert_eq!(read_n(&mut w.client, opened.len()).await, opened);
            w.client.write_all(b"q\r\n").await.unwrap();
            assert_eq!(read_n(&mut w.client, normal.len()).await, normal);
        }

        #[tokio::test]
        async fn gmcp_is_delivered_behind_a_pending_input_to() {
            let mut w = wire().await;
            let proc = bind(
                &w,
                "string package;\nvoid gmcp(string p, string j) { package = p; }\nvoid line(string s) {}",
            )
            .await;
            let func = proc
                .initial_program()
                .lookup_function("line")
                .unwrap()
                .clone();
            let ptr = FunctionPtrBuilder::default()
                .address(FunctionAddress::local(
                    &proc,
                    func,
                    &crate::interpreter::stm::TxnHandle::default(),
                ))
                .build()
                .unwrap();
            w.connection
                .send(ConnectionOp::InputTo(InputTo {
                    ptr: Arc::new(ptr),
                    no_echo: false,
                    mode: InputMode::Line,
                }))
                .unwrap();
            w.client.write_all(&[IAC, DO, GMCP]).await.unwrap();
            w.client.write_all(&gmcp_frame("Core.Ping")).await.unwrap();
            eventually(|| w.vm.global_state.committed_global(&proc, 0u16) != LpcRef::from(0)).await;
            assert!(w.connection.awaits_input(), "the input_to still waits");
        }

        #[tokio::test]
        async fn nothing_is_applied_while_shutting_down() {
            let mut w = wire().await;
            let proc = bind(
                &w,
                "int calls;\nvoid gmcp(string p, string j) { calls += 1; }\nvoid window_size(int c, int r) { calls += 1; }",
            )
            .await;
            w.connection.send(ConnectionOp::Shutdown).unwrap();
            w.connection
                .send(ConnectionOp::SendMessage("z\n".into()))
                .unwrap();
            assert_eq!(read_n(&mut w.client, 3).await, b"z\r\n");
            w.client.write_all(&[IAC, DO, GMCP]).await.unwrap();
            w.client.write_all(&gmcp_frame("Core.Ping")).await.unwrap();
            w.client.write_all(&NAWS_100_40).await.unwrap();
            eventually(|| w.connection.snapshot().cols == 100).await;
            // The snapshot refreshes before the events drain, so only the
            // sentinel's round trip proves they finished.
            w.connection
                .send(ConnectionOp::SendMessage("z\n".into()))
                .unwrap();
            assert_eq!(read_n(&mut w.client, 3).await, b"z\r\n");
            assert_eq!(
                w.vm.global_state.committed_global(&proc, 0u16),
                LpcRef::from(0)
            );
        }

        #[tokio::test]
        async fn a_body_without_the_apply_is_left_alone() {
            let mut w = wire().await;
            let _proc = bind(&w, "int x;").await;
            w.client.write_all(&[IAC, DO, GMCP]).await.unwrap();
            w.client.write_all(&gmcp_frame("Core.Ping")).await.unwrap();
            w.client.write_all(&NAWS_100_40).await.unwrap();
            eventually(|| w.connection.snapshot().cols == 100).await;
            w.connection
                .send(ConnectionOp::SendMessage("z\n".into()))
                .unwrap();
            assert_eq!(read_n(&mut w.client, 3).await, b"z\r\n");
        }

        /// One MSSP reply's variables, in wire order.
        async fn read_mssp(client: &mut DuplexStream) -> Vec<(String, Vec<String>)> {
            assert_eq!(read_n(client, 3).await, [IAC, SB, MSSP]);
            let mut body = Vec::new();
            loop {
                let byte = read_n(client, 1).await[0];
                if byte != IAC {
                    body.push(byte);
                    continue;
                }
                let next = read_n(client, 1).await[0];
                if next == SE {
                    break;
                }
                body.push(next);
            }
            body.split(|&b| b == 1)
                .skip(1)
                .map(|var| {
                    let mut parts = var.split(|&b| b == 2);
                    let name = String::from_utf8(parts.next().unwrap().to_vec()).unwrap();
                    let values = parts
                        .map(|v| String::from_utf8(v.to_vec()).unwrap())
                        .collect();
                    (name, values)
                })
                .collect()
        }

        fn var<'a>(vars: &'a [(String, Vec<String>)], name: &str) -> Option<&'a [String]> {
            vars.iter()
                .find(|(n, _)| n == name)
                .map(|(_, v)| v.as_slice())
        }

        #[tokio::test]
        async fn mssp_merges_the_masters_stats_over_the_defaults() {
            let mut w = wire_with_login(test_config(), false).await;
            let master = indoc! { r#"
                mapping get_mud_stats() {
                    return ([
                        "NAME": "Test MUD",
                        "PORTS": ({ "4000", "4001" }),
                        "AGE": 12,
                        "BAD": 1.5,
                        "MIXED": ({ "a", 1.5, 2 }),
                    ]);
                }
            "# };
            w.vm.initialize_process_from_code("/secure/master.c", master)
                .await
                .unwrap();
            assert!(w.vm.global_state.object_space.master_object().is_some());
            w.client.write_all(&[IAC, DO, MSSP]).await.unwrap();
            let vars = read_mssp(&mut w.client).await;
            let names: Vec<&str> = vars.iter().map(|(n, _)| n.as_str()).collect();
            assert_eq!(
                names,
                [
                    "NAME", "PLAYERS", "UPTIME", "PORT", "CODEBASE", "PORTS", "AGE", "MIXED"
                ],
                "an override keeps its position; new keys are appended in mapping order"
            );
            assert_eq!(var(&vars, "NAME"), Some(&["Test MUD".to_string()][..]));
            assert_eq!(
                var(&vars, "PORTS"),
                Some(&["4000".to_string(), "4001".to_string()][..])
            );
            assert_eq!(var(&vars, "AGE"), Some(&["12".to_string()][..]));
            assert_eq!(var(&vars, "BAD"), None, "a float is skipped");
            assert_eq!(
                var(&vars, "MIXED"),
                Some(&["a".to_string(), "2".to_string()][..]),
                "a float element is skipped, its neighbors kept"
            );
            assert_eq!(var(&vars, "PLAYERS"), Some(&["0".to_string()][..]));
            assert_eq!(
                var(&vars, "PORT"),
                Some(&[w.vm.global_state.config.port.to_string()][..])
            );
            let uptime: u64 = var(&vars, "UPTIME").unwrap()[0].parse().unwrap();
            assert!(uptime > 1_700_000_000, "unix seconds");
            assert!(var(&vars, "CODEBASE").unwrap()[0].starts_with("lpc-rs "));
        }

        #[tokio::test]
        async fn mssp_without_a_usable_master_is_the_defaults() {
            let mut w = wire_with_login(test_config(), false).await;
            w.vm.initialize_process_from_code(
                "/secure/master.c",
                "int get_mud_stats() { return 1; }",
            )
            .await
            .unwrap();
            w.client.write_all(&[IAC, DO, MSSP]).await.unwrap();
            let vars = read_mssp(&mut w.client).await;
            let names: Vec<&str> = vars.iter().map(|(n, _)| n.as_str()).collect();
            assert_eq!(names, ["NAME", "PLAYERS", "UPTIME", "PORT", "CODEBASE"]);
            assert_eq!(var(&vars, "NAME"), Some(&["lpc-rs".to_string()][..]));
        }

        #[tokio::test]
        async fn mssp_counts_the_logged_in() {
            let mut w = wire_with_login(test_config(), false).await;
            w.connection.set_logged_in();
            w.client.write_all(&[IAC, DO, MSSP]).await.unwrap();
            let vars = read_mssp(&mut w.client).await;
            assert_eq!(var(&vars, "PLAYERS"), Some(&["1".to_string()][..]));
        }

        #[tokio::test]
        async fn mssp_while_shutting_down_is_the_defaults() {
            let mut w = wire().await;
            let master = indoc! { r#"
                mapping get_mud_stats() {
                    return ([ "NAME": "Test MUD" ]);
                }
            "# };
            w.vm.initialize_process_from_code("/secure/master.c", master)
                .await
                .unwrap();
            w.connection.send(ConnectionOp::Shutdown).unwrap();
            w.connection
                .send(ConnectionOp::SendMessage("z\n".into()))
                .unwrap();
            assert_eq!(read_n(&mut w.client, 3).await, b"z\r\n");
            w.client.write_all(&[IAC, DO, MSSP]).await.unwrap();
            let vars = read_mssp(&mut w.client).await;
            assert_eq!(var(&vars, "NAME"), Some(&["lpc-rs".to_string()][..]));
        }

        #[tokio::test]
        async fn mssp_runs_the_master_once_per_connection() {
            let mut w = wire().await;
            let master = indoc! { r#"
                int calls;
                mapping get_mud_stats() {
                    calls += 1;
                    return ([ "NAME": "Test MUD" ]);
                }
            "# };
            let proc =
                w.vm.initialize_process_from_code("/secure/master.c", master)
                    .await
                    .unwrap()
                    .context
                    .process;
            w.client.write_all(&[IAC, DO, MSSP]).await.unwrap();
            let vars = read_mssp(&mut w.client).await;
            assert_eq!(var(&vars, "NAME"), Some(&["Test MUD".to_string()][..]));

            // The Q method answers each toggle, and only turning the option
            // back on asks for MSSP again.
            w.client.write_all(&[IAC, DONT, MSSP]).await.unwrap();
            assert_eq!(read_n(&mut w.client, 3).await, [IAC, WONT, MSSP]);
            w.client.write_all(&[IAC, DO, MSSP]).await.unwrap();
            assert_eq!(read_n(&mut w.client, 3).await, [IAC, WILL, MSSP]);
            let vars = read_mssp(&mut w.client).await;
            assert_eq!(var(&vars, "NAME"), Some(&["Test MUD".to_string()][..]));

            assert_eq!(
                w.vm.global_state.committed_global(&proc, 0u16),
                LpcRef::from(1),
                "the cached answer served the second request"
            );
        }

        const ROOM: &str = indoc! { r#"
            void init() {
                add_action("do_look", "look");
                add_action("do_ask", "ask");
                add_action("do_name", "name");
                add_action("do_spam", "spam");
            }
            int do_look() { write("seen\n"); return 1; }
            int do_ask() { write("Name: "); input_to(got_name); return 1; }
            int do_name() { write("Name: "); input_to("got_name"); return 1; }
            void got_name(string s) { write("got " + s + "\n"); }
            int do_spam() {
                int i;
                for (i = 0; i < 300; i++) write("x\n");
                return 1;
            }
        "# };

        /// A body in `ROOM` with verbs, plus `extra` (a `write_prompt`, or not).
        async fn commanding_body(
            w: &Wired,
            extra: &str,
        ) -> Arc<crate::interpreter::process::Process> {
            w.vm.create_process_from_code("/room.c", ROOM)
                .await
                .unwrap();
            let code =
                format!("void create() {{ enable_commands(); move_object(\"/room\"); }}\n{extra}");
            let proc = bind(w, &code).await;
            // `bind` only sets the loop's back-pointer; `write` reaches the
            // wire through the committed connection cell a real login sets.
            w.vm.global_state
                .attach(w.connection.clone(), proc.clone())
                .await;
            proc
        }

        #[tokio::test]
        async fn a_command_ends_with_the_prompt_and_its_mark() {
            let mut w = wire().await;
            commanding_body(&w, "string write_prompt() { return \"> \"; }").await;
            w.client.write_all(&[IAC, DO, EOR]).await.unwrap();
            eventually(|| w.connection.snapshot().eor).await;
            w.client.write_all(b"look\r\n").await.unwrap();
            let mut expected = b"seen\r\n> ".to_vec();
            expected.extend([IAC, EOR_CMD]);
            assert_eq!(read_n(&mut w.client, expected.len()).await, expected);
        }

        #[tokio::test]
        async fn without_eor_the_mark_is_ga() {
            let mut w = wire().await;
            commanding_body(&w, "string write_prompt() { return \"> \"; }").await;
            w.client.write_all(b"look\r\n").await.unwrap();
            let mut expected = b"seen\r\n> ".to_vec();
            expected.extend([IAC, GA]);
            assert_eq!(read_n(&mut w.client, expected.len()).await, expected);
        }

        #[tokio::test]
        async fn a_prompt_that_writes_and_returns_nothing_still_gets_its_mark() {
            let mut w = wire().await;
            commanding_body(&w, "void write_prompt() { write(\"$ \"); }").await;
            w.client.write_all(b"look\r\n").await.unwrap();
            let mut expected = b"seen\r\n$ ".to_vec();
            expected.extend([IAC, GA]);
            assert_eq!(read_n(&mut w.client, expected.len()).await, expected);
        }

        #[tokio::test]
        async fn a_pending_input_to_gets_the_mark_alone() {
            let mut w = wire().await;
            commanding_body(&w, "string write_prompt() { return \"> \"; }").await;
            w.client.write_all(b"ask\r\n").await.unwrap();
            let mut expected = b"Name: ".to_vec();
            expected.extend([IAC, GA]);
            assert_eq!(read_n(&mut w.client, expected.len()).await, expected);
            // The callback's line: its own cycle, and now the body's prompt.
            w.client.write_all(b"bob\r\n").await.unwrap();
            let mut expected = b"got bob\r\n> ".to_vec();
            expected.extend([IAC, GA]);
            assert_eq!(read_n(&mut w.client, expected.len()).await, expected);
        }

        /// CD, LDMud and FluffOS take the handler's name.
        #[tokio::test]
        async fn a_string_names_the_input_to_handler() {
            let mut w = wire().await;
            commanding_body(&w, "").await;
            w.client.write_all(b"name\r\n").await.unwrap();
            let mut expected = b"Name: ".to_vec();
            expected.extend([IAC, GA]);
            assert_eq!(read_n(&mut w.client, expected.len()).await, expected);
            w.client.write_all(b"bob\r\n").await.unwrap();
            assert_eq!(read_n(&mut w.client, 9).await, b"got bob\r\n");
        }

        #[tokio::test]
        async fn a_body_without_write_prompt_gets_no_prompt_and_no_mark() {
            let mut w = wire().await;
            commanding_body(&w, "").await;
            w.client.write_all(b"look\r\n").await.unwrap();
            assert_eq!(read_n(&mut w.client, 6).await, b"seen\r\n");
            w.connection
                .send(ConnectionOp::SendMessage("z\n".into()))
                .unwrap();
            assert_eq!(read_n(&mut w.client, 3).await, b"z\r\n");
        }

        #[tokio::test]
        async fn a_write_prompt_error_is_reported_before_its_mark() {
            let mut w = wire().await;
            commanding_body(&w, "void write_prompt() { int zero; zero = 1 / zero; }").await;
            w.client.write_all(b"look\r\n").await.unwrap();
            let output = tokio::time::timeout(Duration::from_secs(2), async {
                let mut output = Vec::new();
                let mut buf = [0; 1024];
                while !output.ends_with(&[IAC, GA]) {
                    let n = w.client.read(&mut buf).await.unwrap();
                    assert!(n > 0, "the connection closed before its prompt mark");
                    output.extend_from_slice(&buf[..n]);
                }
                output
            })
            .await
            .unwrap();
            assert!(output.starts_with(b"seen\r\n"));
            let message = String::from_utf8_lossy(&output[..output.len() - 2]);
            assert!(
                message.contains("runtime error: Division by zero"),
                "{message}"
            );
            assert!(message.contains(" in write_prompt()"), "{message}");
        }

        #[tokio::test]
        async fn a_client_that_hangs_up_unbinds_its_body_and_tells_it() {
            let w = wire().await;
            let proc = commanding_body(
                &w,
                "int dead;\nvoid net_dead() { dead = interactive() ? 2 : 1; }",
            )
            .await;
            drop(w.client);
            eventually(|| w.vm.global_state.committed_global(&proc, 0u16) == LpcRef::from(1)).await;
            assert!(w.connection.body().is_none());
            assert!(w.vm.global_state.committed_connection(&proc).is_none());
            eventually(|| w.vm.global_state.registry.is_empty()).await;
        }

        /// A server-initiated close unbinds the body but never applies
        /// `net_dead`.
        #[tokio::test]
        async fn a_server_close_unbinds_without_net_dead() {
            let w = wire().await;
            let proc = commanding_body(&w, "int dead;\nvoid net_dead() { dead = 1; }").await;
            w.connection.send(ConnectionOp::Close).unwrap();
            eventually(|| w.vm.global_state.registry.is_empty()).await;
            assert!(w.connection.body().is_none());
            assert!(w.vm.global_state.committed_connection(&proc).is_none());
            assert_eq!(
                w.vm.global_state.committed_global(&proc, 0u16),
                LpcRef::from(0)
            );
        }

        #[tokio::test]
        async fn the_close_of_a_shutdown_says_goodbye() {
            let mut w = wire().await;
            w.connection.send(ConnectionOp::Shutdown).unwrap();
            w.connection.send(ConnectionOp::Close).unwrap();
            assert_eq!(
                read_n(&mut w.client, 30).await,
                b"*** Server shutting down ***\r\n"
            );
        }

        #[tokio::test]
        async fn a_hang_up_while_shutting_down_is_silent() {
            let mut w = wire().await;
            let proc = commanding_body(&w, "int dead;\nvoid net_dead() { dead = 1; }").await;
            w.connection.send(ConnectionOp::Shutdown).unwrap();
            w.connection
                .send(ConnectionOp::SendMessage("z\n".into()))
                .unwrap();
            assert_eq!(read_n(&mut w.client, 3).await, b"z\r\n");
            drop(w.client);
            eventually(|| w.vm.global_state.registry.is_empty()).await;
            assert!(w.connection.body().is_none());
            assert_eq!(
                w.vm.global_state.committed_global(&proc, 0u16),
                LpcRef::from(0)
            );
        }

        /// `test_config`, with the idle kick at `seconds`.
        fn idle_config(seconds: u64) -> Config {
            crate::test_config_builder!()
                .max_idle_time(seconds)
                .build()
                .unwrap()
        }

        /// `IDLE_KICKED` on the wire.
        const KICKED: &[u8] = b"*** Disconnected: idle too long ***\r\n";

        #[tokio::test]
        async fn a_silent_connection_is_kicked_before_login() {
            assert_eq!(KICKED, IDLE_KICKED.replace('\n', "\r\n").as_bytes());
            let mut w = wire_with(idle_config(1)).await;
            assert_eq!(read_n(&mut w.client, KICKED.len()).await, KICKED);
            eventually(|| w.vm.global_state.registry.is_empty()).await;
        }

        /// The clock restarts at each line, and the body hears `net_dead`.
        /// Most of the idle budget is spent before the line: a fixed
        /// deadline from connection start would kick inside the quiet
        /// window.
        #[tokio::test]
        async fn a_line_restarts_the_clock_and_the_kick_tells_the_body() {
            let mut w = wire_with(idle_config(4)).await;
            let proc = commanding_body(&w, "int dead;\nvoid net_dead() { dead = 1; }").await;
            tokio::time::sleep(Duration::from_millis(2000)).await;
            w.client.write_all(b"look\r\n").await.unwrap();
            assert_eq!(read_n(&mut w.client, 6).await, b"seen\r\n");
            let mut probe = [0u8; 1];
            assert!(
                tokio::time::timeout(Duration::from_millis(2500), w.client.read(&mut probe))
                    .await
                    .is_err(),
                "the line pushed the deadline out"
            );
            let mut buf = vec![0; KICKED.len()];
            tokio::time::timeout(Duration::from_secs(4), w.client.read_exact(&mut buf))
                .await
                .expect("the kick lands after the line's own four seconds")
                .unwrap();
            assert_eq!(buf, KICKED);
            eventually(|| w.vm.global_state.committed_global(&proc, 0u16) == LpcRef::from(1)).await;
            assert!(w.connection.body().is_none());
            eventually(|| w.vm.global_state.registry.is_empty()).await;
        }

        /// Bytes that never finish a line do not defer the kick.
        #[tokio::test]
        async fn bytes_without_a_line_do_not_defer_the_kick() {
            let w = wire_with(idle_config(1)).await;
            let (mut read_half, mut write_half) = tokio::io::split(w.client);
            tokio::spawn(async move {
                while write_half.write_all(b"x").await.is_ok() {
                    tokio::time::sleep(Duration::from_millis(100)).await;
                }
            });
            let mut buf = vec![0; KICKED.len()];
            tokio::time::timeout(Duration::from_secs(3), read_half.read_exact(&mut buf))
                .await
                .expect("chatter does not defer the kick")
                .unwrap();
            assert_eq!(buf, KICKED);
        }

        /// The kick line bypasses the outbox's overflow drop.
        #[tokio::test]
        async fn an_overflowed_client_still_hears_the_kick() {
            let mut w = wire_with(idle_config(1)).await;
            flood(&w).await;
            // Past the kick; the client has read nothing, so the overflow
            // cannot have cleared.
            tokio::time::sleep(Duration::from_millis(1300)).await;
            assert!(w.connection.is_overflowed());
            let mut all = Vec::new();
            let mut buf = [0u8; 4096];
            within(async {
                loop {
                    match w.client.read(&mut buf).await {
                        Ok(0) | Err(_) => break,
                        Ok(n) => all.extend_from_slice(&buf[..n]),
                    }
                }
            })
            .await;
            assert!(all.ends_with(KICKED), "the goodbye carries the kick line");
        }

        #[tokio::test]
        async fn a_command_may_queue_more_than_the_old_channel_held() {
            let mut w = wire().await;
            commanding_body(&w, "").await;
            w.client.write_all(b"spam\r\n").await.unwrap();
            let bytes = read_n(&mut w.client, 900).await;
            assert!(bytes.chunks(3).all(|line| line == b"x\r\n"));
        }

        #[tokio::test]
        async fn two_lines_in_one_read_reach_the_input_to() {
            let mut w = wire().await;
            commanding_body(&w, "").await;
            w.client.write_all(b"ask\r\nbob\r\n").await.unwrap();
            let mut expected = b"Name: ".to_vec();
            expected.extend([IAC, GA]);
            expected.extend(b"got bob\r\n");
            assert_eq!(read_n(&mut w.client, expected.len()).await, expected);
        }

        /// `TRUNCATED` on the wire.
        const MARKER: &[u8] = b"*** Output truncated ***\r\n";

        /// Eighty KiB-sized messages: past the high-water mark even with the
        /// pipe's 4 KiB taken, while the client reads nothing.
        async fn flood(w: &Wired) {
            let line = format!("{}\n", "x".repeat(1023));
            for _ in 0..80 {
                w.connection
                    .send(ConnectionOp::SendMessage(line.clone()))
                    .unwrap();
            }
            eventually(|| w.connection.is_overflowed()).await;
        }

        /// Read until the truncation line has arrived: what came before it,
        /// and whatever followed it in the same reads.
        async fn read_past_marker(client: &mut DuplexStream) -> (Vec<u8>, Vec<u8>) {
            assert_eq!(
                MARKER,
                TRUNCATED.replace('\n', "\r\n").as_bytes(),
                "MARKER is TRUNCATED on the wire"
            );
            let mut got = Vec::new();
            let mut buf = [0u8; 4096];
            within(async {
                loop {
                    let n = client.read(&mut buf).await.unwrap();
                    assert!(n > 0, "EOF before the marker");
                    got.extend_from_slice(&buf[..n]);
                    if let Some(at) = got.windows(MARKER.len()).position(|w| w == MARKER) {
                        let after = got.split_off(at + MARKER.len());
                        got.truncate(at);
                        break (got, after);
                    }
                }
            })
            .await
        }

        /// `have` topped up to `n` bytes.
        async fn read_to(client: &mut DuplexStream, mut have: Vec<u8>, n: usize) -> Vec<u8> {
            let more = read_n(client, n - have.len()).await;
            have.extend(more);
            have
        }

        #[tokio::test]
        async fn a_client_that_stops_reading_is_told_once_and_then_nothing() {
            let mut w = wire().await;
            flood(&w).await;
            w.connection
                .send(ConnectionOp::SendMessage("dropped\n".into()))
                .unwrap();
            let (before, after) = read_past_marker(&mut w.client).await;
            assert!(before.len() >= 60 * 1024, "the flood before the marker");
            assert!(
                before.iter().all(|b| matches!(b, b'x' | b'\r' | b'\n')),
                "only the flood precedes the marker"
            );
            assert!(after.is_empty());
            let mut rest = [0u8; 8];
            assert!(
                tokio::time::timeout(Duration::from_millis(200), w.client.read(&mut rest))
                    .await
                    .is_err(),
                "nothing follows the marker"
            );
            assert!(!w.connection.is_overflowed(), "recovered once drained");
        }

        #[tokio::test]
        async fn output_resumes_once_the_client_catches_up() {
            let mut w = wire().await;
            flood(&w).await;
            let (_, after) = read_past_marker(&mut w.client).await;
            assert!(after.is_empty());
            w.connection
                .send(ConnectionOp::SendMessage("after\n".into()))
                .unwrap();
            assert_eq!(read_n(&mut w.client, 7).await, b"after\r\n");
        }

        #[tokio::test]
        async fn input_waits_while_output_is_not_taken() {
            let mut w = wire().await;
            commanding_body(&w, "").await;
            flood(&w).await;
            // Not read while overflowed: its output lands after the marker.
            w.client.write_all(b"look\r\n").await.unwrap();
            let (_, after) = read_past_marker(&mut w.client).await;
            assert_eq!(read_to(&mut w.client, after, 6).await, b"seen\r\n");
        }

        #[tokio::test]
        async fn close_reaches_a_client_that_is_not_reading() {
            let w = wire().await;
            flood(&w).await;
            w.connection.send(ConnectionOp::Close).unwrap();
            // The goodbye gives up after GOODBYE_FLUSH.
            eventually(|| w.vm.global_state.registry.is_empty()).await;
            assert!(w.connection.is_dead());
        }

        #[tokio::test]
        async fn shutdown_says_goodbye_then_closes_and_waits_for_the_loop() {
            let mut w = wire().await;
            commanding_body(&w, "").await;
            let master = indoc! { r#"
                void shutdown() { tell_object(find_object("/body"), "bye\n"); }
            "# };
            w.vm.initialize_process_from_code("/secure/master.c", master)
                .await
                .unwrap();

            w.vm.shutdown().await.unwrap();

            assert_eq!(read_n(&mut w.client, 5).await, b"bye\r\n");
            assert_eq!(
                read_n(&mut w.client, 30).await,
                b"*** Server shutting down ***\r\n"
            );
            let mut rest = [0u8; 8];
            assert_eq!(
                within(w.client.read(&mut rest)).await.unwrap(),
                0,
                "EOF after the goodbye"
            );
            assert!(
                w.vm.global_state.registry.is_empty(),
                "shutdown returned only once the loop had left"
            );
            assert!(w.connection.body().is_none());
        }

        #[tokio::test]
        async fn reverse_lookup_records_the_loopback_host_name() {
            let address: SocketAddr = "127.0.0.1:4000".parse().unwrap();
            let expected = tokio::task::spawn_blocking(move || {
                dns_lookup::lookup_addr(&address.ip()).expect("loopback has a local host name")
            })
            .await
            .unwrap();
            assert_ne!(expected, address.ip().to_string());
            let (tx, _rx) = mpsc::unbounded_channel();
            let connection = Arc::new(Connection::new(address, tx));

            Telnet::resolve_host_name(connection.clone());
            eventually(|| connection.host_name().is_some()).await;

            assert_eq!(connection.host_name(), Some(expected.as_str()));
        }

        #[tokio::test]
        async fn a_zero_byte_write_closes_and_unregisters_the_connection() {
            use std::{
                io,
                pin::Pin,
                task::{Context, Poll},
            };

            struct ZeroWriter;

            impl AsyncWrite for ZeroWriter {
                fn poll_write(
                    self: Pin<&mut Self>,
                    _cx: &mut Context<'_>,
                    _bytes: &[u8],
                ) -> Poll<io::Result<usize>> {
                    Poll::Ready(Ok(0))
                }

                // Keep flush pending so an incorrectly accepted zero-byte write can time out.
                fn poll_flush(self: Pin<&mut Self>, _cx: &mut Context<'_>) -> Poll<io::Result<()>> {
                    Poll::Pending
                }

                fn poll_shutdown(
                    self: Pin<&mut Self>,
                    _cx: &mut Context<'_>,
                ) -> Poll<io::Result<()>> {
                    Poll::Ready(Ok(()))
                }
            }

            let mut vm = Vm::new(test_config());
            let (_client, reader) = tokio::io::duplex(4096);
            let stream = tokio::io::join(reader, ZeroWriter);
            within(Telnet::connection_loop(
                stream,
                ADDR.parse().unwrap(),
                TaskTemplate::from(vm.global_state.clone()),
            ))
            .await;

            assert!(
                matches!(vm.next_op(), Some(VmOp::InitiateLogin(connection)) if connection.is_dead())
            );
            assert!(vm.global_state.registry.is_empty());
        }

        #[tokio::test]
        async fn prompt_cycles_skip_shutdown_and_overflow_then_resume_after_drain() {
            let vm = Vm::new(test_config());
            let body = vm
                .initialize_process_from_code(
                    "/prompt-body.c",
                    "int calls; string write_prompt() { calls++; return \"> \"; }",
                )
                .await
                .unwrap()
                .context
                .process;
            let template = TaskTemplate::from(vm.global_state.clone());
            let mut expected_calls = 0;
            for shutting_down in [false, true] {
                for overflowed in [false, true] {
                    let (tx, mut rx) = mpsc::unbounded_channel();
                    let connection = Arc::new(Connection::new(ADDR.parse().unwrap(), tx));
                    connection.set_body(Some(body.clone()));
                    let mut session = Session::new();
                    let mut outbox = Outbox::new(connection.clone(), 64);
                    if overflowed {
                        outbox.send(&mut session, Op::Text(&"x".repeat(64)));
                        outbox.fill_from(&mut session);
                    }
                    assert_eq!(outbox.is_overflowed(), overflowed);
                    let mut shutdown = shutting_down;
                    let flow = Telnet::handle_op(
                        Some(ConnectionOp::PromptCycle),
                        &mut session,
                        &connection,
                        &template,
                        &mut shutdown,
                        &mut outbox,
                    )
                    .await;
                    assert!(matches!(flow, Flow::Continue));
                    let should_prompt = !shutting_down && !overflowed;
                    let after = vm.global_state.committed_global(&body, 0u16);
                    expected_calls += LpcIntInner::from(should_prompt);
                    assert_eq!(after, LpcRef::from(expected_calls));
                    assert_eq!(rx.try_recv().is_ok(), should_prompt);
                    if overflowed && !shutting_down {
                        outbox.wrote(outbox.pending().len());
                        assert!(!outbox.is_overflowed());
                        Telnet::handle_op(
                            Some(ConnectionOp::PromptCycle),
                            &mut session,
                            &connection,
                            &template,
                            &mut shutdown,
                            &mut outbox,
                        )
                        .await;
                        expected_calls += 1;
                        assert_eq!(
                            vm.global_state.committed_global(&body, 0u16),
                            LpcRef::from(expected_calls)
                        );
                        assert!(
                            matches!(rx.try_recv(), Ok(ConnectionOp::Prompt(text)) if text == "> ")
                        );
                    }
                }
            }
        }

        #[tokio::test]
        async fn leaving_a_replaced_connection_keeps_and_reports_its_replacement() {
            use tracing::instrument::WithSubscriber;

            use crate::test_support::log_capture::LogCapture;

            for replaced in [false, true] {
                let vm = Vm::new(test_config());
                let template = TaskTemplate::from(vm.global_state.clone());
                let (tx, _rx) = mpsc::unbounded_channel();
                let old = Arc::new(Connection::new(ADDR.parse().unwrap(), tx.clone()));
                let newer = Arc::new(Connection::new(old.address, tx));
                vm.global_state.registry.insert(old.clone());
                if replaced {
                    vm.global_state.registry.insert(newer.clone());
                }
                let log = LogCapture::default();

                Telnet::leave(&old, &template, Departure::Server, false)
                    .with_subscriber(log.subscriber("lpc_rs::telnet=trace"))
                    .await;

                assert!(old.is_dead());
                assert_eq!(
                    log.contents()
                        .contains("left after a reconnect took its address"),
                    replaced
                );
                if replaced {
                    assert!(Arc::ptr_eq(
                        &vm.global_state.registry.get(old.address).unwrap(),
                        &newer
                    ));
                    assert!(!newer.is_dead());
                } else {
                    assert!(vm.global_state.registry.is_empty());
                }
            }
        }
    }
}
