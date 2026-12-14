use std::{borrow::Cow, collections::HashMap, fmt::Debug, fs, path::Path};

use derive_builder::Builder;
use lpc_rs_core::lpc_path::{LibRoot, LpcPath, ResolvedPath};
use lpc_rs_errors::{Result, lpc_error, span::Span};
use tracing::warn;
use tracing_subscriber::{EnvFilter, fmt, layer::SubscriberExt, util::SubscriberInitExt};
use ustr::{Ustr, ustr};

use crate::{
    debug_log::DebugLog,
    tls::{TlsConfig, boolean_setting, outside_mudlib},
};

const DEFAULT_MAX_INHERIT_DEPTH: u8 = 10;
const DEFAULT_MAX_EXECUTION_TIME: u64 = 5_000;
const DEFAULT_GC_INTERVAL: u64 = 300;
const DEFAULT_CLEAN_UP_INTERVAL: u64 = 600;
const DEFAULT_MAX_PENDING_OUTPUT: usize = 64 * 1024;
const DEFAULT_MAX_IDLE_TIME: u64 = 0;

/// The main struct that handles runtime use configurations.
#[derive(Debug, Builder)]
#[builder(
    build_fn(private, name = "build_config", error = "lpc_rs_errors::LpcError"),
    pattern = "owned"
)]
#[readonly::make]
pub struct Config {
    /// Representation of absent LPC values, fixed for this VM's lifetime.
    #[builder(default)]
    pub null_mode: lpc_rs_core::null_mode::NullMode,

    /// Preserve the scheduling command giver in call-outs, fixed for this VM's lifetime.
    #[builder(default)]
    pub call_out_preserve_player: bool,

    /// Visit the newest arrival first in each inventory (default true).
    #[builder(default = "true")]
    pub inventory_newest_first: bool,

    #[builder(setter(into, strip_option), default = "None")]
    pub auto_include_file: Option<Ustr>,

    /// The file every object inherits first, as an in-game path with or
    /// without its `.c`.
    #[builder(setter(into, strip_option), default = "None")]
    pub auto_inherit_file: Option<Ustr>,

    #[builder(setter(into), default = "ustr(\"0.0.0.0\")")]
    pub bind_address: Ustr,

    #[builder(setter(into, strip_option), default = "Some(ustr(\"STDOUT\"))")]
    pub server_log_file: Option<Ustr>,

    /// Tracing directives loaded from the explicit environment file.
    #[builder(setter(into, strip_option), default)]
    pub log_filter: Option<String>,

    #[builder(setter(into, strip_option), default = "None")]
    pub debug_log: Option<DebugLog>,

    #[builder(setter(custom), default = "ustr(\"\")")]
    pub lib_dir: Ustr,

    #[builder(default = "ustr(\"/secure/master.c\")")]
    pub master_object: Ustr,

    /// Wall-clock evaluation allowance in milliseconds across conflict retries; defaults to 5,000.
    /// Compilation during evaluation, backoff and retry admission share it; zero disables it.
    #[builder(setter(into), default = "DEFAULT_MAX_EXECUTION_TIME")]
    pub max_execution_time: u64,

    /// Seconds a connection may go without a line of input before the
    /// driver disconnects it; `0` for no limit.
    #[builder(setter(into), default = "DEFAULT_MAX_IDLE_TIME")]
    pub max_idle_time: u64,

    #[builder(default = "DEFAULT_MAX_INHERIT_DEPTH")]
    pub max_inherit_depth: u8,

    /// Bytes pending to one client before its output is truncated; `0` for
    /// no bound.
    #[builder(setter(into), default = "DEFAULT_MAX_PENDING_OUTPUT")]
    pub max_pending_output: usize,

    /// Bytes queued or in flight to one snoop observer; must be positive.
    #[builder(setter(into), default = "65536")]
    pub max_pending_snoop: usize,

    /// Native TCP resources per VM, including pending transport disposal; must be positive.
    #[builder(default = "256")]
    pub max_sockets: usize,

    /// Admitted output bytes per native TCP stream; must be positive.
    #[builder(default = "65536")]
    pub max_pending_socket_output: usize,

    /// Admitted nonempty writes per native TCP stream; must be positive.
    #[builder(default = "128")]
    pub max_pending_socket_writes: usize,

    /// Undelivered input bytes per native TCP stream; must be positive.
    #[builder(default = "65536")]
    pub max_pending_socket_input: usize,

    /// Pending accepted children and an unpublished accept slot per listener; must be positive.
    #[builder(default = "16")]
    pub max_pending_socket_accepts: usize,

    /// Milliseconds allowed for native TCP DNS resolution and connection; must be positive.
    #[builder(default = "10000")]
    pub socket_connect_timeout: usize,

    /// Milliseconds allowed to drain an explicitly closed TCP stream; must be positive.
    #[builder(default = "10000")]
    pub socket_close_timeout: usize,

    /// Seconds between garbage-collection passes; `0` disables them.
    #[builder(setter(into), default = "DEFAULT_GC_INTERVAL")]
    pub gc_interval: u64,

    /// Minimum idle seconds before an object is queried for cleanup; zero disables queries.
    #[builder(setter(into), default = "DEFAULT_CLEAN_UP_INTERVAL")]
    pub clean_up_interval: u64,

    /// Idle seconds before compiler-cache entries expire; zero disables both caches.
    #[builder(default = "300")]
    pub compiler_cache_idle_time: u64,

    /// Maximum retained parsed programs; zero disables the parser cache.
    #[builder(default = "256")]
    pub parser_cache_max_entries: usize,

    /// Conservative byte budget for parsed syntax; zero disables the parser cache.
    #[builder(default = "67108864")]
    pub parser_cache_max_bytes: usize,

    /// Maximum retained prepared macro definitions; zero disables the definition cache.
    #[builder(default = "4096")]
    pub definition_cache_max_entries: usize,

    /// Conservative byte budget for macro preparation; zero disables the definition cache.
    #[builder(default = "8388608")]
    pub definition_cache_max_bytes: usize,

    /// The simul-efun file, as an in-game path with or without its `.c`.
    #[builder(setter(into, strip_option), default = "None")]
    pub simul_efun_file: Option<Ustr>,

    /// In-game include search directories; entries escaping the lib root are invalid.
    #[builder(setter(custom), default = "vec![]")]
    pub system_include_dirs: Vec<Ustr>,

    /// Plaintext listener port and the numeric `__PORT__` value used during compilation.
    #[builder(default = "24960")]
    pub port: u16,

    /// Whether to accept plaintext Telnet connections.
    #[builder(default = "true")]
    pub telnet_enabled: bool,

    /// Certificate files and port for the optional TLS listener.
    #[builder(setter(strip_option), default)]
    pub tls: Option<TlsConfig>,
}

/// Read an explicit dotenv file without modifying the process environment.
pub fn read_env<P: AsRef<Path>>(path: Option<P>) -> Result<HashMap<String, String>> {
    let mut values = HashMap::new();
    if let Some(path) = path {
        let vars = dotenvy::from_path_iter(path.as_ref()).map_err(|e| {
            lpc_error!("cannot read configuration {}: {e}", path.as_ref().display())
        })?;
        for pair in vars {
            let (key, value) = pair
                .map_err(|_| lpc_error!("invalid configuration in {}", path.as_ref().display()))?;
            values.insert(key.to_uppercase(), value);
        }
    }
    values.extend(std::env::vars().map(|(key, value)| (key.to_uppercase(), value)));
    Ok(values)
}

/// The in-game file a setting names; `Some(None)` for a blank value, which
/// turns the file off (an `LPC_`-prefixed blank wins over a plain variable
/// the shell exports).
fn optional_in_game_file(value: Option<&String>, lib_dir: &str) -> Option<Option<Ustr>> {
    let value = value?;
    if value.trim().is_empty() {
        return Some(None);
    }
    let canon = LibRoot::new(lib_dir).in_game(value, "/");
    Some(Some(ustr(canon.to_string_lossy().as_ref())))
}

fn in_game_include_dirs(dirs: &[Ustr], lib_dir: &str) -> Result<Vec<Ustr>> {
    let root = LibRoot::new(lib_dir);
    dirs.iter()
        .map(|dir| {
            root.include_dir(dir.as_str())
                .map(|path| ustr(&path.to_string_lossy()))
                .ok_or_else(|| {
                    lpc_error!("invalid system include directory `{dir}`: path escapes lib_dir")
                })
        })
        .collect()
}

fn numeric_setting<T: std::str::FromStr>(
    env: &HashMap<String, String>,
    key: &str,
    current: Option<T>,
) -> Result<Option<T>>
where
    T::Err: std::fmt::Display,
{
    crate::tls::setting(env, key)
        .map(|value| {
            value
                .parse::<T>()
                .map_err(|e| lpc_error!("invalid {key}: {e}"))
        })
        .transpose()
        .map(|value| value.or(current))
}

impl ConfigBuilder {
    /// Validate include paths, listener settings, and TLS private-material placement.
    pub fn build(self) -> Result<Config> {
        let mut config = self.build_config()?;
        if config.max_pending_snoop == 0 {
            return Err(lpc_error!("MAX_PENDING_SNOOP must be positive"));
        }
        for (name, value) in [
            ("MAX_SOCKETS", config.max_sockets),
            ("MAX_PENDING_SOCKET_INPUT", config.max_pending_socket_input),
            (
                "MAX_PENDING_SOCKET_ACCEPTS",
                config.max_pending_socket_accepts,
            ),
            ("SOCKET_CONNECT_TIMEOUT", config.socket_connect_timeout),
            ("SOCKET_CLOSE_TIMEOUT", config.socket_close_timeout),
            (
                "MAX_PENDING_SOCKET_OUTPUT",
                config.max_pending_socket_output,
            ),
            (
                "MAX_PENDING_SOCKET_WRITES",
                config.max_pending_socket_writes,
            ),
        ] {
            if value == 0 {
                return Err(lpc_error!("{name} must be positive"));
            }
        }
        config.system_include_dirs =
            in_game_include_dirs(&config.system_include_dirs, config.lib_dir.as_str())?;
        if !config.telnet_enabled && config.tls.is_none() {
            return Err(lpc_error!("TELNET_ENABLED=false requires TLS_PORT"));
        }
        if let Some(tls) = &config.tls {
            if tls.port == config.port && config.telnet_enabled && tls.port != 0 {
                return Err(lpc_error!("TLS_PORT and PORT must be different"));
            }
            outside_mudlib(&tls.files.private_key, config.lib_dir.as_str())?;
        }
        Ok(config)
    }

    /// Set config values from the environment, optionally loading an explicit `dotenv` file first.
    /// If `env_path` is `None`, no file is loaded.
    pub async fn load_env<P>(self, env_path: Option<P>) -> Result<Self>
    where
        P: AsRef<Path>,
    {
        let env = read_env(env_path)?;

        let debug_log = {
            let path = env
                .get("LPC_DEBUG_LOG_FILE")
                .or_else(|| env.get("DEBUG_LOG_FILE"))
                .map(|x| ustr(x))
                .unwrap_or_else(|| ustr("STDOUT"));

            DebugLog::from_str(path).await
        };

        let lib_dir = env
            .get("LPC_LIB_DIR")
            .or_else(|| env.get("LIB_DIR"))
            .and_then(|x| canonicalized_path(x).ok())
            .or(self.lib_dir);

        // No LIB_DIR means no lib dir, not a panic: the optional-file arms fall back to "".
        let lib_dir_str = lib_dir.map(|d| d.to_string()).unwrap_or_default();

        Ok(Self {
            compiler_cache_idle_time: numeric_setting(
                &env,
                "COMPILER_CACHE_IDLE_TIME",
                self.compiler_cache_idle_time,
            )?,
            parser_cache_max_entries: numeric_setting(
                &env,
                "PARSER_CACHE_MAX_ENTRIES",
                self.parser_cache_max_entries,
            )?,
            parser_cache_max_bytes: numeric_setting(
                &env,
                "PARSER_CACHE_MAX_BYTES",
                self.parser_cache_max_bytes,
            )?,
            definition_cache_max_entries: numeric_setting(
                &env,
                "DEFINITION_CACHE_MAX_ENTRIES",
                self.definition_cache_max_entries,
            )?,
            definition_cache_max_bytes: numeric_setting(
                &env,
                "DEFINITION_CACHE_MAX_BYTES",
                self.definition_cache_max_bytes,
            )?,
            max_sockets: numeric_setting(&env, "MAX_SOCKETS", self.max_sockets)?,
            max_pending_socket_input: numeric_setting(
                &env,
                "MAX_PENDING_SOCKET_INPUT",
                self.max_pending_socket_input,
            )?,
            max_pending_socket_accepts: numeric_setting(
                &env,
                "MAX_PENDING_SOCKET_ACCEPTS",
                self.max_pending_socket_accepts,
            )?,
            socket_connect_timeout: numeric_setting(
                &env,
                "SOCKET_CONNECT_TIMEOUT",
                self.socket_connect_timeout,
            )?,
            socket_close_timeout: numeric_setting(
                &env,
                "SOCKET_CLOSE_TIMEOUT",
                self.socket_close_timeout,
            )?,
            max_pending_socket_output: numeric_setting(
                &env,
                "MAX_PENDING_SOCKET_OUTPUT",
                self.max_pending_socket_output,
            )?,
            max_pending_socket_writes: numeric_setting(
                &env,
                "MAX_PENDING_SOCKET_WRITES",
                self.max_pending_socket_writes,
            )?,
            call_out_preserve_player: Some(boolean_setting(
                &env,
                "CALL_OUT_PRESERVE_PLAYER",
                self.call_out_preserve_player.unwrap_or(false),
            )?),
            inventory_newest_first: Some(boolean_setting(
                &env,
                "INVENTORY_NEWEST_FIRST",
                self.inventory_newest_first.unwrap_or(true),
            )?),
            null_mode: crate::tls::setting(&env, "NULL_MODE")
                .map(|value| value.parse().map_err(|error| lpc_error!("{}", error)))
                .transpose()?
                .or(self.null_mode),
            log_filter: crate::tls::setting(&env, "RUST_LOG")
                .map(|value| Some(value.to_owned()))
                .or(self.log_filter),
            tls: if crate::tls::setting(&env, "TLS_PORT").is_some() {
                Some(TlsConfig::from_env(&env)?)
            } else {
                self.tls
            },
            telnet_enabled: Some(boolean_setting(
                &env,
                "TELNET_ENABLED",
                self.telnet_enabled.unwrap_or(true),
            )?),
            auto_include_file: optional_in_game_file(
                env.get("LPC_AUTO_INCLUDE_FILE")
                    .or_else(|| env.get("AUTO_INCLUDE_FILE")),
                &lib_dir_str,
            )
            .or(self.auto_include_file),
            auto_inherit_file: optional_in_game_file(
                env.get("LPC_AUTO_INHERIT_FILE")
                    .or_else(|| env.get("AUTO_INHERIT_FILE")),
                &lib_dir_str,
            )
            .or(self.auto_inherit_file),
            bind_address: env
                .get("LPC_BIND_ADDRESS")
                .or_else(|| env.get("BIND_ADDRESS"))
                .map(|x| ustr(x))
                .or(self.bind_address),
            server_log_file: env
                .get("LPC_SERVER_LOG_FILE")
                .or_else(|| env.get("SERVER_LOG_FILE"))
                .map(|x| canonicalized_path(x).ok())
                .or(self.server_log_file),
            debug_log: Some(Some(debug_log)),
            lib_dir,
            master_object: env
                .get("LPC_MASTER_OBJECT")
                .or_else(|| env.get("MASTER_OBJECT"))
                .map(|x| {
                    let canon = LibRoot::new(&lib_dir_str).in_game(x, "/");
                    ustr(canon.to_string_lossy().as_ref())
                })
                .or(self.master_object),
            max_execution_time: env
                .get("LPC_MAX_EXECUTION_TIME")
                .or_else(|| env.get("MAX_EXECUTION_TIME"))
                .map(|x| x.parse::<u64>().unwrap())
                .or(self.max_execution_time),
            max_idle_time: env
                .get("LPC_MAX_IDLE_TIME")
                .or_else(|| env.get("MAX_IDLE_TIME"))
                .map(|x| x.parse::<u64>().unwrap())
                .or(self.max_idle_time),
            max_inherit_depth: env
                .get("LPC_MAX_INHERIT_DEPTH")
                .or_else(|| env.get("MAX_INHERIT_DEPTH"))
                .map(|x| x.parse::<u8>().unwrap())
                .or(self.max_inherit_depth),
            max_pending_output: env
                .get("LPC_MAX_PENDING_OUTPUT")
                .or_else(|| env.get("MAX_PENDING_OUTPUT"))
                .map(|x| x.parse::<usize>().unwrap())
                .or(self.max_pending_output),
            max_pending_snoop: env
                .get("LPC_MAX_PENDING_SNOOP")
                .or_else(|| env.get("MAX_PENDING_SNOOP"))
                .map(|x| {
                    x.parse::<usize>()
                        .map_err(|e| lpc_error!("invalid MAX_PENDING_SNOOP: {e}"))
                })
                .transpose()?
                .or(self.max_pending_snoop),
            gc_interval: env
                .get("LPC_GC_INTERVAL")
                .or_else(|| env.get("GC_INTERVAL"))
                .map(|x| x.parse::<u64>().unwrap())
                .or(self.gc_interval),
            clean_up_interval: env
                .get("LPC_CLEAN_UP_INTERVAL")
                .or_else(|| env.get("CLEAN_UP_INTERVAL"))
                .map(|x| x.parse::<u64>().unwrap())
                .or(self.clean_up_interval),
            port: env
                .get("LPC_PORT")
                .or_else(|| env.get("PORT"))
                .map(|x| x.parse::<u16>().unwrap())
                .or(self.port),
            simul_efun_file: optional_in_game_file(
                env.get("LPC_SIMUL_EFUN_FILE")
                    .or_else(|| env.get("SIMUL_EFUN_FILE")),
                &lib_dir_str,
            )
            .or(self.simul_efun_file),
            system_include_dirs: env
                .get("LPC_SYSTEM_INCLUDE_DIRS")
                .or_else(|| env.get("SYSTEM_INCLUDE_DIRS"))
                .map(|x| x.split(':').map(ustr).collect())
                .or_else(|| self.system_include_dirs.clone()),
        })
    }

    pub fn lib_dir<S>(mut self, lib_dir: S) -> Self
    where
        S: Into<String>,
    {
        let dir = match canonicalized_path(lib_dir.into()) {
            Ok(x) => x,
            Err(e) => {
                let path = canonicalized_path(".").unwrap();
                warn!("Unable to get canonical path for `lib_dir`: {e}. Using `{path}` instead.");
                path
            }
        };

        self.lib_dir = Some(ustr(&dir));

        self
    }

    /// Set in-game include directories; building rejects entries escaping the lib root.
    pub fn system_include_dirs<T>(mut self, dirs: Vec<T>) -> Self
    where
        T: Into<Ustr>,
    {
        self.system_include_dirs = Some(dirs.into_iter().map(Into::into).collect());
        self
    }
}

impl Config {
    /// The source file of the configured simul efuns as one canonical
    /// in-game path — `/secure/simul_efuns`, `/secure/simul_efuns.c` and
    /// `secure/simul_efuns` all name `/secure/simul_efuns.c` — or `None`
    /// when no file is configured.
    pub fn simul_efun_source(&self) -> Option<LpcPath> {
        let file = self.simul_efun_file.as_ref()?;
        Some(LpcPath::new_in_game(file.as_str(), "/", &*self.lib_dir).source_file())
    }

    /// Resolve and name paths under this configuration's mudlib root.
    pub fn paths(&self) -> LibRoot<'_> {
        LibRoot::new(self.lib_dir.as_str())
    }

    /// Confine a path and attach the caller's source span to a path error.
    pub fn validate_in_game_path(
        &self,
        path: &LpcPath,
        span: Option<Span>,
    ) -> Result<ResolvedPath> {
        self.paths()
            .confine(path)
            .map_err(|e| lpc_error!(span, "{e}"))
    }

    fn tracing_filter(&self) -> EnvFilter {
        let builder = EnvFilter::builder().with_default_directive(tracing::Level::INFO.into());
        match &self.log_filter {
            Some(value) => builder.parse_lossy(value),
            None => builder.with_env_var("RUST_LOG").from_env_lossy(),
        }
    }

    /// Set up the global tracing subscriber for the server logs.
    /// This will panic if called multiple times.
    pub fn init_tracing_subscriber(&self) {
        let registry = tracing_subscriber::registry().with(self.tracing_filter());

        let file = self.server_log_file.as_deref().unwrap_or("STDOUT");

        match file {
            "STDOUT" => registry
                .with(fmt::Layer::default().with_writer(std::io::stdout))
                .init(),
            "STDERR" => registry
                .with(fmt::Layer::default().with_writer(std::io::stderr))
                .init(),
            s => registry
                .with(fmt::Layer::default().with_writer(fs::File::create(s).unwrap()))
                .init(),
        }
    }

    /// Log a message to the debug log, if one is configured.
    pub async fn debug_log<M>(&self, msg: M)
    where
        M: Into<Cow<'static, str>> + Send,
    {
        if let Some(debug_log) = &self.debug_log {
            debug_log.log(msg).await;
        } else {
            println!("{}", msg.into());
        }
    }
}

impl Default for Config {
    fn default() -> Self {
        ConfigBuilder::default().build().unwrap()
    }
}

fn canonicalized_path<P>(path: P) -> Result<Ustr>
where
    P: AsRef<Path>,
{
    let path = path.as_ref();
    match fs::canonicalize(path) {
        Ok(y) => Ok(ustr(&y.to_string_lossy())),
        Err(e) => Err(lpc_error!(
            "failed to canonicalize `{}`: {e}",
            path.display()
        )),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn pending_output_defaults_to_sixty_four_kibibytes() {
        assert_eq!(Config::default().max_pending_output, 65_536);
    }

    #[test]
    fn listener_ports_collide_only_when_both_listeners_use_the_same_fixed_port() {
        let dir = tempfile::tempdir().unwrap();
        let lib = dir.path().join("lib");
        fs::create_dir(&lib).unwrap();
        for (telnet, port, tls_port, valid) in [
            (true, 4040, 4040, false),
            (true, 4040, 4041, true),
            (false, 4040, 4040, true),
            (true, 0, 0, true),
        ] {
            let result = ConfigBuilder::default()
                .lib_dir(lib.to_string_lossy().into_owned())
                .telnet_enabled(telnet)
                .port(port)
                .tls(TlsConfig {
                    port: tls_port,
                    files: crate::tls::CertificateFiles {
                        certificate: dir.path().join("keys/cert.pem"),
                        private_key: dir.path().join("keys/key.pem"),
                    },
                })
                .build();

            assert_eq!(result.is_ok(), valid, "{telnet} {port} {tls_port}");
        }
    }

    #[tokio::test]
    async fn configured_debug_logs_receive_forwarded_messages() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("debug.log");
        let log = DebugLog::from_str(path.to_str().unwrap()).await;
        let config = ConfigBuilder::default().debug_log(log).build().unwrap();

        config.debug_log("forwarded message").await;
        config.debug_log.as_ref().unwrap().flush().await;

        assert_eq!(fs::read_to_string(path).unwrap(), "forwarded message");
    }

    #[test]
    fn tracing_initialization_writes_to_the_selected_file() {
        const CHILD_LOG: &str = "LPC_RS_MUTATION_TRACING_CHILD_LOG";
        if let Some(path) = std::env::var_os(CHILD_LOG) {
            let config = ConfigBuilder::default()
                .server_log_file(path.to_str().unwrap())
                .log_filter("info")
                .build()
                .unwrap();
            config.init_tracing_subscriber();
            tracing::info!("selected log destination");
            return;
        }

        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("server.log");
        let output = std::process::Command::new(std::env::current_exe().unwrap())
            .args([
                "--exact",
                "config::tests::tracing_initialization_writes_to_the_selected_file",
            ])
            .env(CHILD_LOG, &path)
            .output()
            .unwrap();

        assert!(
            output.status.success(),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
        assert!(
            fs::read_to_string(path)
                .unwrap()
                .contains("selected log destination")
        );
    }

    #[tokio::test]
    async fn compiler_cache_settings_load_with_prefix_precedence_and_report_invalid_values() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("compiler-caches.env");
        fs::write(&path, "COMPILER_CACHE_IDLE_TIME=10\nLPC_COMPILER_CACHE_IDLE_TIME=20\nPARSER_CACHE_MAX_ENTRIES=3\nPARSER_CACHE_MAX_BYTES=100\nDEFINITION_CACHE_MAX_ENTRIES=5\nDEFINITION_CACHE_MAX_BYTES=200\n").unwrap();
        let config = ConfigBuilder::default()
            .load_env(Some(&path))
            .await
            .unwrap()
            .build()
            .unwrap();
        assert_eq!(
            (
                config.compiler_cache_idle_time,
                config.parser_cache_max_entries,
                config.parser_cache_max_bytes,
                config.definition_cache_max_entries,
                config.definition_cache_max_bytes
            ),
            (20, 3, 100, 5, 200)
        );
        for name in [
            "COMPILER_CACHE_IDLE_TIME",
            "PARSER_CACHE_MAX_ENTRIES",
            "PARSER_CACHE_MAX_BYTES",
            "DEFINITION_CACHE_MAX_ENTRIES",
            "DEFINITION_CACHE_MAX_BYTES",
        ] {
            for value in ["-1", "typo", "18446744073709551616"] {
                fs::write(&path, format!("LPC_{name}={value}\n")).unwrap();
                let error = ConfigBuilder::default()
                    .load_env(Some(&path))
                    .await
                    .err()
                    .unwrap();
                assert!(error.message().contains(name));
            }
            fs::write(&path, format!("LPC_{name}=0\n")).unwrap();
            ConfigBuilder::default()
                .load_env(Some(&path))
                .await
                .unwrap()
                .build()
                .unwrap();
        }
    }

    #[test]
    fn native_socket_limits_reject_zero() {
        for builder in [
            ConfigBuilder::default().max_sockets(0),
            ConfigBuilder::default().max_pending_socket_output(0),
            ConfigBuilder::default().max_pending_socket_writes(0),
            ConfigBuilder::default().max_pending_socket_input(0),
            ConfigBuilder::default().max_pending_socket_accepts(0),
        ] {
            assert!(builder.build().is_err());
        }
    }

    #[tokio::test]
    async fn native_socket_limits_load_from_explicit_environment() {
        let defaults = Config::default();
        assert_eq!(
            (
                defaults.max_sockets,
                defaults.max_pending_socket_output,
                defaults.max_pending_socket_writes
            ),
            (256, 65536, 128)
        );
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("sockets.env");
        fs::write(&path, "LPC_MAX_SOCKETS=3\nLPC_MAX_PENDING_SOCKET_OUTPUT=16\nLPC_MAX_PENDING_SOCKET_WRITES=2\n").unwrap();
        let config = ConfigBuilder::default()
            .load_env(Some(&path))
            .await
            .unwrap()
            .build()
            .unwrap();
        assert_eq!(
            (
                config.max_sockets,
                config.max_pending_socket_output,
                config.max_pending_socket_writes
            ),
            (3, 16, 2)
        );
    }

    #[tokio::test]
    async fn native_socket_input_and_accept_limits_load_both_names() {
        let defaults = Config::default();
        assert_eq!(
            (
                defaults.max_pending_socket_input,
                defaults.max_pending_socket_accepts
            ),
            (65536, 16)
        );
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("socket-input.env");
        fs::write(&path, "MAX_PENDING_SOCKET_INPUT=7\nMAX_PENDING_SOCKET_ACCEPTS=2\nLPC_MAX_PENDING_SOCKET_INPUT=11\n").unwrap();
        let config = ConfigBuilder::default()
            .load_env(Some(&path))
            .await
            .unwrap()
            .build()
            .unwrap();
        assert_eq!(
            (
                config.max_pending_socket_input,
                config.max_pending_socket_accepts
            ),
            (11, 2)
        );
        for key in ["MAX_PENDING_SOCKET_INPUT", "MAX_PENDING_SOCKET_ACCEPTS"] {
            fs::write(&path, format!("LPC_{key}=0\n")).unwrap();
            assert!(
                ConfigBuilder::default()
                    .load_env(Some(&path))
                    .await
                    .unwrap()
                    .build()
                    .is_err()
            );
        }
    }

    #[test]
    fn native_socket_settings_parse_both_names_and_prefer_prefix() {
        for key in [
            "MAX_SOCKETS",
            "MAX_PENDING_SOCKET_OUTPUT",
            "MAX_PENDING_SOCKET_WRITES",
            "MAX_PENDING_SOCKET_INPUT",
            "MAX_PENDING_SOCKET_ACCEPTS",
        ] {
            let mut env = HashMap::from([(key.to_string(), "10".to_string())]);
            assert_eq!(numeric_setting(&env, key, Some(3)).unwrap(), Some(10));
            env.insert(format!("LPC_{key}"), "20".to_string());
            assert_eq!(numeric_setting(&env, key, Some(3)).unwrap(), Some(20));
            for value in ["bad", "-1", "99999999999999999999999999999999"] {
                env.insert(format!("LPC_{key}"), value.to_string());
                assert!(numeric_setting::<usize>(&env, key, None).is_err());
            }
        }
    }

    #[tokio::test]
    async fn native_socket_timeouts_are_positive_milliseconds_and_load_both_names() {
        let defaults = Config::default();
        assert_eq!(
            (
                defaults.socket_connect_timeout,
                defaults.socket_close_timeout
            ),
            (10000, 10000)
        );
        for builder in [
            ConfigBuilder::default().socket_connect_timeout(0),
            ConfigBuilder::default().socket_close_timeout(0),
        ] {
            assert!(builder.build().is_err());
        }
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("socket-timeouts.env");
        fs::write(
            &path,
            "SOCKET_CONNECT_TIMEOUT=321\nSOCKET_CLOSE_TIMEOUT=654\nLPC_SOCKET_CLOSE_TIMEOUT=987\n",
        )
        .unwrap();
        let config = ConfigBuilder::default()
            .load_env(Some(&path))
            .await
            .unwrap()
            .build()
            .unwrap();
        assert_eq!(
            (config.socket_connect_timeout, config.socket_close_timeout),
            (321, 987)
        );
        for key in ["SOCKET_CONNECT_TIMEOUT", "SOCKET_CLOSE_TIMEOUT"] {
            for invalid in ["0", "bad", "-1", "999999999999999999999999999999999"] {
                fs::write(&path, format!("LPC_{key}={invalid}\n")).unwrap();
                assert!(match ConfigBuilder::default().load_env(Some(&path)).await {
                    Ok(builder) => builder.build().is_err(),
                    Err(_) => true,
                });
            }
        }
    }

    #[tokio::test]
    async fn snoop_budget_is_positive_and_configurable() {
        assert_eq!(Config::default().max_pending_snoop, 65536);
        assert!(
            ConfigBuilder::default()
                .max_pending_snoop(0usize)
                .build()
                .is_err()
        );
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("snoop.env");
        for key in ["LPC_MAX_PENDING_SNOOP", "MAX_PENDING_SNOOP"] {
            fs::write(&path, format!("{key}=1234\n")).unwrap();
            assert_eq!(
                ConfigBuilder::default()
                    .load_env(Some(&path))
                    .await
                    .unwrap()
                    .build()
                    .unwrap()
                    .max_pending_snoop,
                1234
            );
        }
        fs::write(&path, "MAX_PENDING_SNOOP=bad\n").unwrap();
        assert!(
            ConfigBuilder::default()
                .load_env(Some(&path))
                .await
                .is_err()
        );
    }

    #[tokio::test]
    async fn call_out_player_preservation_configuration() {
        assert!(
            !ConfigBuilder::default()
                .build()
                .unwrap()
                .call_out_preserve_player
        );
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("mud.env");
        for (text, builder_value, expected) in [
            ("", true, true),
            ("CALL_OUT_PRESERVE_PLAYER=true\n", false, true),
            ("LPC_CALL_OUT_PRESERVE_PLAYER=false\n", true, false),
            (
                "CALL_OUT_PRESERVE_PLAYER=false\nLPC_CALL_OUT_PRESERVE_PLAYER=true\n",
                false,
                true,
            ),
        ] {
            fs::write(&path, text).unwrap();
            let config = ConfigBuilder::default()
                .call_out_preserve_player(builder_value)
                .load_env(Some(&path))
                .await
                .unwrap()
                .build()
                .unwrap();
            assert_eq!(config.call_out_preserve_player, expected, "{text}");
        }
        fs::write(&path, "LPC_CALL_OUT_PRESERVE_PLAYER=perhaps\n").unwrap();
        let error = ConfigBuilder::default()
            .load_env(Some(&path))
            .await
            .err()
            .unwrap();
        assert!(error.to_string().contains("CALL_OUT_PRESERVE_PLAYER"));
    }

    #[tokio::test]
    async fn inventory_defaults_to_newest_first_and_allows_oldest_first() {
        let defaults = ConfigBuilder::default().build().unwrap();
        assert!(defaults.inventory_newest_first);
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("mud.env");
        fs::write(
            &path,
            "INVENTORY_NEWEST_FIRST=true\nLPC_INVENTORY_NEWEST_FIRST=false\n",
        )
        .unwrap();
        let config = ConfigBuilder::default()
            .load_env(Some(&path))
            .await
            .unwrap()
            .build()
            .unwrap();
        assert!(!config.inventory_newest_first);
    }

    #[tokio::test]
    async fn null_mode_is_loaded_from_the_config_file() {
        use lpc_rs_core::null_mode::NullMode;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("mud.env");
        for (text, expected) in [
            ("NULL_MODE=distinct\n", NullMode::Distinct),
            ("LPC_NULL_MODE=zero\n", NullMode::Zero),
        ] {
            fs::write(&path, text).unwrap();
            let config = ConfigBuilder::default()
                .load_env(Some(&path))
                .await
                .unwrap()
                .build()
                .unwrap();
            assert_eq!(config.null_mode, expected);
        }
        fs::write(&path, "NULL_MODE=other\n").unwrap();
        let error = ConfigBuilder::default()
            .load_env(Some(&path))
            .await
            .err()
            .unwrap();
        assert!(error.to_string().contains("NULL_MODE"));
    }

    #[tokio::test]
    async fn explicit_config_files_fail_closed() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("mud.env");
        assert!(
            ConfigBuilder::default()
                .load_env(Some(&path))
                .await
                .is_err()
        );
        fs::write(&path, "broken = 'unterminated").unwrap();
        assert!(
            ConfigBuilder::default()
                .load_env(Some(&path))
                .await
                .is_err()
        );
        fs::write(&path, "TLS_PORT=not-a-port").unwrap();
        assert!(
            ConfigBuilder::default()
                .load_env(Some(&path))
                .await
                .is_err()
        );
    }

    #[test]
    fn reading_a_config_file_does_not_export_its_settings() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("mud.env");
        let key = format!("LPC_CONFIG_TEST_{}", std::process::id());
        fs::write(&path, format!("{key}=hello\nPATH=from-file\n")).unwrap();
        let values = read_env(Some(&path)).unwrap();
        assert_eq!(values[&key], "hello");
        assert!(std::env::var(key).is_err());
        assert_eq!(values["PATH"], std::env::var("PATH").unwrap());
    }

    #[test]
    fn disabling_both_listeners_is_an_error() {
        assert!(
            ConfigBuilder::default()
                .telnet_enabled(false)
                .build()
                .is_err()
        );
    }

    #[tokio::test]
    async fn dotenv_logging_directives_reach_the_subscriber_without_being_exported() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("mud.env");
        fs::write(&path, "LPC_RUST_LOG=info,lpc_rs::applies=debug\n").unwrap();
        let config = ConfigBuilder::default()
            .load_env(Some(&path))
            .await
            .unwrap()
            .build()
            .unwrap();
        let expected =
            std::env::var("LPC_RUST_LOG").unwrap_or_else(|_| "info,lpc_rs::applies=debug".into());
        assert_eq!(config.log_filter.as_deref(), Some(expected.as_str()));
        assert_eq!(
            config.tracing_filter().to_string(),
            EnvFilter::builder()
                .with_default_directive(tracing::Level::INFO.into())
                .parse_lossy(expected)
                .to_string()
        );
    }

    #[test]
    fn config_build_rejects_escaping_include_directories_in_any_search_position() {
        for dirs in [
            vec!["../private", "/include"],
            vec!["/include", "../private"],
        ] {
            let error = ConfigBuilder::default()
                .system_include_dirs(dirs)
                .lib_dir(".")
                .build()
                .unwrap_err();
            assert_eq!(
                error.to_string(),
                "invalid system include directory `../private`: path escapes lib_dir"
            );
            assert!(
                !error
                    .diagnostic_string()
                    .contains(env!("CARGO_MANIFEST_DIR"))
            );
        }
    }

    #[test]
    fn include_directory_settings_preserve_search_order_and_explicit_root() {
        let given = "/include:/sys/../shared:/"
            .split(':')
            .map(ustr)
            .collect::<Vec<_>>();
        let dirs = in_game_include_dirs(&given, "/home/mud/lib").unwrap();
        assert_eq!(dirs, [ustr("/include"), ustr("/shared"), ustr("/")]);
    }

    #[test]
    fn simul_efun_source_is_the_source_file_however_the_config_spells_it() {
        for spelling in [
            "/secure/simul_efuns",
            "/secure/simul_efuns.c",
            "secure/simul_efuns",
        ] {
            let config = ConfigBuilder::default()
                .simul_efun_file(spelling)
                .build()
                .unwrap();
            assert_eq!(
                config.simul_efun_source().unwrap().to_string(),
                "/secure/simul_efuns.c",
                "{spelling}"
            );
        }
    }

    #[test]
    fn simul_efun_source_is_none_when_no_file_is_configured() {
        assert!(Config::default().simul_efun_source().is_none());
    }

    #[test]
    fn an_absent_optional_file_leaves_the_builder_alone() {
        assert_eq!(optional_in_game_file(None, "/lib"), None);
    }

    #[test]
    fn a_blank_optional_file_means_none() {
        for blank in ["", "  ", "\t"] {
            assert_eq!(
                optional_in_game_file(Some(&blank.to_string()), "/lib"),
                Some(None),
                "{blank:?}"
            );
        }
    }

    #[test]
    fn a_named_optional_file_is_its_in_game_path() {
        let got = optional_in_game_file(Some(&"/secure/x".to_string()), "/lib");
        assert_eq!(got, Some(Some(ustr("/secure/x"))));
    }

    #[test]
    fn an_optional_file_with_no_lib_dir_set_does_not_panic() {
        // `load_env` falls back to "" for lib_dir when no LIB_DIR is configured;
        // neither arm of the caller's value should panic on that empty string.
        assert_eq!(optional_in_game_file(None, ""), None);
        assert_eq!(
            optional_in_game_file(Some(&"/secure/x".to_string()), ""),
            Some(Some(ustr("/secure/x")))
        );
    }

    #[test]
    fn cleanup_defaults_to_ten_minutes_and_can_be_disabled() {
        assert_eq!(Config::default().clean_up_interval, 600);
        assert_eq!(
            ConfigBuilder::default()
                .clean_up_interval(0u64)
                .build()
                .unwrap()
                .clean_up_interval,
            0
        );
    }

    #[test]
    fn gc_interval_defaults_to_five_minutes() {
        assert_eq!(Config::default().gc_interval, 300);
        assert_eq!(
            ConfigBuilder::default()
                .gc_interval(0u64)
                .build()
                .unwrap()
                .gc_interval,
            0
        );
    }

    mod test_validate_in_game_path {
        use super::*;

        #[test]
        fn test_validate_in_game_path() {
            let config = Config::default();
            let path = LpcPath::new_in_game("/foo/bar.c", "/", &*config.lib_dir);
            let result = config.validate_in_game_path(&path, None);
            assert!(result.is_ok());
        }

        // note: this doesn't actually fail, because the path is canonicalized before it checks.
        // #[test]
        // fn test_validate_in_game_path_outside_lib_dir() {
        //     let config = Config::default();
        //     let path = LpcPath::from("/../baz/../../foo/bar.c");
        //     println!("path: {:?}", path);
        //     let result = config.validate_in_game_path(&path, None);
        //     println!("result: {:?}", result);
        //     assert_eq!(result.unwrap_err().to_string(), "foo");
        // }
    }
}
