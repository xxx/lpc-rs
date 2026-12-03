use std::{
    net::SocketAddr,
    sync::{
        Arc, OnceLock,
        atomic::{AtomicBool, AtomicU64, Ordering},
    },
    time::Instant,
};

use arc_swap::{ArcSwap, ArcSwapOption};
use lpc_rs_telnet::{InputMode, Opt, Session, TerminalInfo};
use tokio::sync::mpsc::{UnboundedSender, error::SendError};

use crate::{
    interpreter::{function_type::function_ptr::FunctionPtr, process::Process},
    telnet::ops::ConnectionOp,
};

/// A callback awaiting a line or character of input from the user.
#[derive(Debug, Clone)]
pub struct InputTo {
    /// The function to call when we receive input.
    pub ptr: Arc<FunctionPtr>,

    /// Whether the client should hide input while this callback is pending.
    pub no_echo: bool,

    /// Whether the callback consumes a line or one Unicode scalar.
    pub mode: InputMode,
}

impl PartialEq for InputTo {
    fn eq(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.ptr, &other.ptr)
            && self.no_echo == other.no_echo
            && self.mode == other.mode
    }
}

/// What the session has learned about the client; every field always
/// answerable, unknown is zero.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Snapshot {
    /// Window columns; 0 until NAWS reports.
    pub cols: u16,
    /// Window rows; 0 until NAWS reports.
    pub rows: u16,
    /// The charset CHARSET settled on; `None` until it does.
    pub charset: Option<String>,
    /// GMCP is on.
    pub gmcp: bool,
    /// MXP is on.
    pub mxp: bool,
    /// EOR is on.
    pub eor: bool,
    /// Client names and color capabilities reported through TTYPE/MTTS.
    pub terminal: TerminalInfo,
}

impl Snapshot {
    /// The session's knowledge right now.
    pub fn of(session: &Session) -> Self {
        let (cols, rows) = session.naws().unwrap_or((0, 0));
        Self {
            cols,
            rows,
            charset: session.charset().map(str::to_owned),
            gmcp: session.is_on(Opt::Gmcp),
            mxp: session.is_on(Opt::Mxp),
            eor: session.is_on(Opt::Eor),
            terminal: session.terminal().clone(),
        }
    }
}

/// A connection from a user. The binding module and the `Exec` flush write
/// its body; the loop writes its input callback and cached snoop registration.
#[derive(Debug)]
pub struct Connection {
    /// The address of the client.
    pub address: SocketAddr,

    /// The client's host name, once reverse DNS answers.
    host_name: OnceLock<String>,

    /// The body the loop dispatches lines to.
    process: ArcSwapOption<Process>,

    /// The loop's channel.
    tx: UnboundedSender<ConnectionOp>,

    /// The callback for the next line or character.
    input_to: ArcSwapOption<InputTo>,

    prompt_pending: AtomicBool,

    snoop: ArcSwapOption<crate::interpreter::snooping::Registration>,
    has_snoop: AtomicBool,

    /// The loop's mirror of the session, for readers that never see it.
    snapshot: ArcSwap<Snapshot>,

    /// Set by `detach`; a pending `Effect::Exec` flush checks it. SeqCst: the
    /// flush's body store and this flag's store must be totally ordered.
    dead: AtomicBool,

    /// `logon()` returned non-zero.
    logged_in: AtomicBool,

    /// The outbox passed its high-water mark; the loop's write.
    overflowed: AtomicBool,

    /// When the connection began; `last_line` counts from it.
    epoch: Instant,

    /// Whole seconds after `epoch` of the client's last line of input.
    last_line: AtomicU64,
}

impl Connection {
    pub(crate) fn set_snoop(
        &self,
        registration: Option<Arc<crate::interpreter::snooping::Registration>>,
    ) {
        let active = registration.is_some();
        self.snoop.store(registration);
        self.has_snoop.store(active, Ordering::Release);
    }

    pub(crate) fn stop_snoop(&self, id: crate::interpreter::stm::VarId) {
        if self.snoop.load().as_ref().is_some_and(|r| r.id == id) {
            self.set_snoop(None);
        }
    }

    pub(crate) fn observe(&self, text: &str, direction: &'static str, newline: bool) {
        if !self.has_snoop.load(Ordering::Acquire) {
            return;
        }
        if let Some(registration) = self.snoop.load().as_ref() {
            registration.capture(text, direction, newline);
        }
    }

    /// Creates a new [`Connection`].
    pub fn new(address: SocketAddr, connection_tx: UnboundedSender<ConnectionOp>) -> Self {
        Self {
            address,
            host_name: OnceLock::new(),
            process: ArcSwapOption::from(None),
            tx: connection_tx,
            input_to: ArcSwapOption::from(None),
            prompt_pending: AtomicBool::new(false),
            snoop: ArcSwapOption::from(None),
            has_snoop: AtomicBool::new(false),
            snapshot: ArcSwap::default(),
            dead: AtomicBool::new(false),
            logged_in: AtomicBool::new(false),
            overflowed: AtomicBool::new(false),
            epoch: Instant::now(),
            last_line: AtomicU64::new(0),
        }
    }

    /// The client's host name; `None` until reverse DNS answers, or ever
    /// when it has no name.
    pub fn host_name(&self) -> Option<&str> {
        self.host_name.get().map(String::as_str)
    }

    /// Record the reverse-DNS answer; the first answer stands.
    pub fn set_host_name(&self, name: String) {
        let _ = self.host_name.set(name);
    }

    /// The body the loop dispatches to; `None` between bindings.
    pub fn body(&self) -> Option<Arc<Process>> {
        self.process.load_full()
    }

    /// Point the loop at `body` — the binding module's and the `Exec` flush's
    /// write, nobody else's.
    pub(crate) fn set_body(&self, body: Option<Arc<Process>>) {
        self.process.store(body);
    }

    /// Queue `op` for the connection task; `Err` once that task has exited.
    pub fn send(&self, op: ConnectionOp) -> Result<(), SendError<ConnectionOp>> {
        self.tx.send(op)
    }

    pub(crate) fn request_prompt(&self) {
        if !self.prompt_pending.swap(true, Ordering::AcqRel)
            && self.send(ConnectionOp::PromptCycle).is_err()
        {
            self.prompt_dequeued();
        }
    }

    pub(crate) fn prompt_dequeued(&self) {
        self.prompt_pending.store(false, Ordering::Release);
    }

    /// A sender for effects recorded against this connection.
    pub(crate) fn sender(&self) -> UnboundedSender<ConnectionOp> {
        self.tx.clone()
    }

    /// A line or character callback is waiting for input.
    pub fn awaits_input(&self) -> bool {
        self.input_to.load().is_some()
    }

    /// The waiting `input_to`, without taking it — the GC marker's peek.
    pub(crate) fn input_to(&self) -> Option<Arc<InputTo>> {
        self.input_to.load_full()
    }

    /// Set, or clear, the callback for the next line or character.
    pub(crate) fn set_input_to(&self, input_to: Option<InputTo>) {
        self.input_to.store(input_to.map(Arc::new));
    }

    /// Take the waiting `input_to`, leaving none.
    pub(crate) fn take_input_to(&self) -> Option<Arc<InputTo>> {
        self.input_to.swap(None)
    }

    /// `detach` has run on this connection.
    pub fn is_dead(&self) -> bool {
        self.dead.load(Ordering::SeqCst)
    }

    /// Record that `detach` ran.
    pub(crate) fn mark_dead(&self) {
        self.dead.store(true, Ordering::SeqCst);
    }

    /// `logon()` returned non-zero on this connection.
    pub fn is_logged_in(&self) -> bool {
        self.logged_in.load(Ordering::Acquire)
    }

    /// Record a successful `logon()`.
    pub(crate) fn set_logged_in(&self) {
        self.logged_in.store(true, Ordering::Release);
    }

    /// The client is not taking its output; text to it is being dropped.
    pub fn is_overflowed(&self) -> bool {
        self.overflowed.load(Ordering::Acquire)
    }

    /// Mirror the outbox's state.
    pub(crate) fn set_overflowed(&self, overflowed: bool) {
        self.overflowed.store(overflowed, Ordering::Release);
    }

    /// Seconds since the client's last line of input — or since the
    /// connection began, before any line.
    pub fn idle(&self) -> u64 {
        self.epoch
            .elapsed()
            .as_secs()
            .saturating_sub(self.last_line.load(Ordering::Acquire))
    }

    /// A line of input arrived; the idle clock restarts.
    pub(crate) fn mark_line(&self) {
        self.last_line
            .store(self.epoch.elapsed().as_secs(), Ordering::Release);
    }

    /// What the session knows about this client right now.
    pub fn snapshot(&self) -> Arc<Snapshot> {
        self.snapshot.load_full()
    }

    /// Mirror `session`; a store only when something changed.
    pub(crate) fn refresh(&self, session: &Session) {
        let next = Snapshot::of(session);
        if **self.snapshot.load() != next {
            self.snapshot.store(Arc::new(next));
        }
    }
}

impl PartialEq for Connection {
    fn eq(&self, other: &Self) -> bool {
        self.address == other.address
    }
}

impl Eq for Connection {}

#[cfg(test)]
mod tests {
    use lpc_rs_telnet::Session;

    use super::*;

    const IAC: u8 = 255;
    const SB: u8 = 250;
    const SE: u8 = 240;
    const DO: u8 = 253;
    const NAWS: u8 = 31;
    const GMCP: u8 = 201;

    fn input_callback() -> InputTo {
        use crate::interpreter::function_type::{
            function_address::FunctionAddress, function_ptr::FunctionPtrBuilder,
        };

        InputTo {
            ptr: Arc::new(
                FunctionPtrBuilder::default()
                    .address(FunctionAddress::Efun(ustr::ustr("write_socket")))
                    .build()
                    .unwrap(),
            ),
            no_echo: false,
            mode: InputMode::Line,
        }
    }

    #[test]
    fn callback_equality_uses_pointer_identity_and_input_options() {
        let original = input_callback();
        assert_eq!(original, original.clone());
        assert_ne!(
            original,
            InputTo {
                ptr: Arc::new((*original.ptr).clone()),
                ..original.clone()
            }
        );
        assert_ne!(
            original,
            InputTo {
                no_echo: true,
                ..original.clone()
            }
        );
        assert_ne!(
            original,
            InputTo {
                mode: InputMode::Character,
                ..original.clone()
            }
        );
    }

    #[test]
    fn host_name_keeps_the_first_answer() {
        let (tx, _rx) = tokio::sync::mpsc::unbounded_channel();
        let connection = Connection::new("127.0.0.1:1".parse().unwrap(), tx);
        assert_eq!(connection.host_name(), None);
        connection.set_host_name("first.example".into());
        assert_eq!(connection.host_name(), Some("first.example"));
        connection.set_host_name("second.example".into());
        assert_eq!(connection.host_name(), Some("first.example"));
    }

    #[test]
    fn callback_peeks_preserve_the_pending_value_until_taken() {
        let (tx, _rx) = tokio::sync::mpsc::unbounded_channel();
        let connection = Connection::new("127.0.0.1:1".parse().unwrap(), tx);
        let callback = InputTo {
            no_echo: true,
            mode: InputMode::Character,
            ..input_callback()
        };
        connection.set_input_to(Some(callback.clone()));
        assert!(connection.awaits_input());
        let peeked = connection.input_to().unwrap();
        assert_eq!(peeked.as_ref(), &callback);
        let taken = connection.take_input_to().unwrap();
        assert!(Arc::ptr_eq(&peeked, &taken));
        assert!(!connection.awaits_input());
        assert!(connection.input_to().is_none());
        connection.set_input_to(Some(callback));
        connection.set_input_to(None);
        assert!(connection.take_input_to().is_none());
    }

    #[test]
    fn connection_equality_uses_the_client_address() {
        let (tx, _rx) = tokio::sync::mpsc::unbounded_channel();
        let first = Connection::new("127.0.0.1:1".parse().unwrap(), tx.clone());
        let same_address = Connection::new(first.address, tx.clone());
        same_address.mark_dead();
        same_address.set_overflowed(true);
        let other = Connection::new("127.0.0.1:2".parse().unwrap(), tx);
        assert_eq!(first, same_address);
        assert_ne!(first, other);
    }

    #[test]
    fn a_line_restarts_the_idle_clock() {
        let (tx, _rx) = tokio::sync::mpsc::unbounded_channel();
        let connection = Connection::new("127.0.0.1:1".parse().unwrap(), tx);
        std::thread::sleep(std::time::Duration::from_millis(1100));
        assert!(connection.idle() >= 1);
        connection.mark_line();
        assert_eq!(connection.idle(), 0);
    }

    #[test]
    fn a_fresh_session_knows_nothing() {
        assert_eq!(Snapshot::of(&Session::new()), Snapshot::default());
    }

    #[test]
    fn the_snapshot_reads_naws_and_option_state() {
        let mut session = Session::new();
        session.feed(&[IAC, DO, GMCP, IAC, SB, NAWS, 0, 100, 0, 40, IAC, SE]);
        assert_eq!(
            Snapshot::of(&session),
            Snapshot {
                cols: 100,
                rows: 40,
                charset: None,
                gmcp: true,
                mxp: false,
                eor: false,
                terminal: TerminalInfo::default(),
            }
        );
    }

    #[test]
    fn refresh_stores_only_on_change() {
        let (tx, _rx) = tokio::sync::mpsc::unbounded_channel();
        let addr = "127.0.0.1:1".parse().unwrap();
        let connection = Connection::new(addr, tx);
        let mut session = Session::new();
        let before = connection.snapshot();
        connection.refresh(&session);
        assert!(
            Arc::ptr_eq(&before, &connection.snapshot()),
            "unchanged: same Arc"
        );
        session.feed(&[IAC, DO, GMCP]);
        connection.refresh(&session);
        assert!(connection.snapshot().gmcp);
    }

    #[test]
    fn a_fresh_connection_is_unbound_and_flagless() {
        let (tx, _rx) = tokio::sync::mpsc::unbounded_channel();
        let connection = Connection::new("127.0.0.1:1".parse().unwrap(), tx);
        assert!(connection.body().is_none());
        assert!(!connection.awaits_input());
        assert!(!connection.is_dead());
        assert!(!connection.is_logged_in());
        assert!(!connection.is_overflowed());
        connection.set_body(Some(Arc::new(Process::default())));
        assert!(connection.body().is_some());
        connection.mark_dead();
        connection.set_logged_in();
        assert!(connection.is_dead());
        assert!(connection.is_logged_in());
        connection.set_overflowed(true);
        assert!(connection.is_overflowed());
        connection.set_overflowed(false);
        assert!(!connection.is_overflowed());
        assert!(connection.take_input_to().is_none());
    }
}
