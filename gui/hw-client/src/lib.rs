//! Reads, record edits, receiving addresses, reports and interactive sync through the JSON commands of `hw`.
//!
//! The client runs the given executable with the caller's environment. Use a
//! worker thread for these blocking calls. Each call waits for its subprocess
//! to exit, and a ledger read loads the complete transaction history in memory.

mod activity;
mod addresses;
mod directory;
mod edit;
mod failure;
mod holdings;
mod monthly;
mod report;
mod sync;
mod transaction;
mod wire;

use std::collections::{BTreeMap, BTreeSet};
use std::fmt;
use std::io;
use std::path::PathBuf;
use std::process::{Command, Stdio};

pub use addresses::{Address, AddressBalance};
pub use directory::{ContactEntry, ContactHolder, TagUsage};
pub use edit::{Edit, Record, check_tag};
pub use failure::{CommandFailure, FailedNetwork, Reason};
pub use holdings::{Coin, CoinBalance, CoinLock};
pub use monthly::{BalancePoint, Day, Month, MonthFigures, ParseDayError, Summary, Unconfirmed};
pub use report::{Report, ReportFilter};
pub use sync::{MovedLock, RebroadcastIssue, SyncResult, SyncedPool};
#[cfg(unix)]
pub use sync::{Progress, ScanQuestion, SyncControl, SyncEvent, SyncStep};
pub use transaction::{
    BlockRef, CoinHold, Contact, NonstandardInput, NonstandardOutput, OtherPortfolio, OutPoint,
    OwnInput, OwnOutput, PastGap, Pending, Rival, Spender, Tag, Transaction,
};
use wire::Reply;
pub use wire::{Balance, LastSync, Network, Portfolio, PortfolioRef, PortfolioScope};

/// A wallet command that could not be completed. Display and Debug omit subprocess output.
pub enum Error {
    /// The process could not be started or its output could not be collected.
    Process {
        command: &'static str,
        kind: io::ErrorKind,
    },
    /// `hw` reported a command error.
    Command {
        command: &'static str,
        failure: CommandFailure,
    },
    /// `hw` exited unsuccessfully without a command error.
    Exit {
        command: &'static str,
        code: Option<i32>,
    },
    /// The result did not match the requested command or transaction scope.
    InvalidResponse { command: &'static str },
    /// The network name is not a valid command argument.
    InvalidNetwork,
    /// The requested account type is unavailable on this network.
    InvalidAccountType,
    /// The report uses an unsupported filter or an unsuitable output path.
    InvalidReport,
    /// A scoped edit needs a portfolio and an unambiguous target.
    InvalidEdit,
    /// A tag the command-line parser would reject before producing JSON.
    InvalidTag,
    /// An unsuitable contact label.
    InvalidLabel,
    /// Pending payments changed while the client was reading history.
    PendingChanged,
    /// This client stopped the sync and received no final result.
    Stopped,
}

impl Error {
    /// The reason when `hw` gave one this client recognizes.
    pub fn reason(&self) -> Option<Reason> {
        match self {
            Self::Command { failure, .. } => failure.reason(),
            _ => None,
        }
    }

    /// The `hw` sentence. Treat it as untrusted plain text and keep it out of logs.
    pub fn message(&self) -> Option<&str> {
        match self {
            Self::Command { failure, .. } => Some(failure.message()),
            _ => None,
        }
    }

    /// The network of the failing store, when provided by `hw`.
    pub fn network(&self) -> Option<&str> {
        match self {
            Self::Command { failure, .. } => failure.network(),
            _ => None,
        }
    }
}

impl fmt::Debug for Error {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Process { command, kind } => out
                .debug_struct("Process")
                .field("command", command)
                .field("kind", kind)
                .finish(),
            Self::Command { command, .. } => out
                .debug_struct("Command")
                .field("command", command)
                .finish(),
            Self::Exit { command, code } => out
                .debug_struct("Exit")
                .field("command", command)
                .field("code", code)
                .finish(),
            Self::InvalidResponse { command } => out
                .debug_struct("InvalidResponse")
                .field("command", command)
                .finish(),
            Self::InvalidNetwork => out.write_str("InvalidNetwork"),
            Self::InvalidAccountType => out.write_str("InvalidAccountType"),
            Self::InvalidReport => out.write_str("InvalidReport"),
            Self::InvalidEdit => out.write_str("InvalidEdit"),
            Self::InvalidTag => out.write_str("InvalidTag"),
            Self::InvalidLabel => out.write_str("InvalidLabel"),
            Self::PendingChanged => out.write_str("PendingChanged"),
            Self::Stopped => out.write_str("Stopped"),
        }
    }
}

impl fmt::Display for Error {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Process { command, kind } => write!(out, "Could not run hw {command} ({kind})."),
            Self::Command { command, .. } => write!(out, "hw {command} reported an error."),
            Self::Exit {
                command,
                code: Some(code),
            } => write!(out, "hw {command} exited with status {code}."),
            Self::Exit {
                command,
                code: None,
            } => write!(out, "hw {command} was interrupted."),
            Self::InvalidResponse { command } => {
                write!(out, "hw {command} returned an unexpected response.")
            }
            Self::InvalidNetwork => out.write_str("Invalid network name."),
            Self::InvalidAccountType => out.write_str("Invalid account type for this network."),
            Self::InvalidReport => out.write_str("Invalid report request."),
            Self::InvalidEdit => out.write_str("Invalid wallet edit."),
            Self::InvalidTag => out.write_str("Use up to 32 letters (a–z), digits, hyphens or underscores. Start with a letter or digit."),
            Self::InvalidLabel => out.write_str("Use a single line without control characters or spaces at either end."),
            Self::PendingChanged => {
                out.write_str("Pending payments changed. Refresh to read them again.")
            }
            Self::Stopped => out.write_str("Sync stopped."),
        }
    }
}

impl std::error::Error for Error {}

/// The configured amount unit and the portfolios visible to `hw`.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Overview {
    pub unit: String,
    /// Shown networks in configuration order, even without a portfolio.
    pub networks: Vec<String>,
    /// Shown networks configured without a server. Local reads still work.
    pub offline_networks: BTreeSet<String>,
    pub portfolios: Vec<Portfolio>,
}

/// Runs hw commands with closed standard input and reads their JSON.
#[derive(Clone)]
pub struct Client {
    executable: PathBuf,
}

fn valid_hash(hash: &str) -> bool {
    hash.len() == 64 && hash.bytes().all(|byte| byte.is_ascii_hexdigit())
}

fn valid_network(network: &str) -> bool {
    !network.is_empty()
        && network
            .bytes()
            .all(|byte| byte.is_ascii_lowercase() || byte.is_ascii_digit())
}

impl Client {
    /// Use a path to `hw`, or a name to look up on `PATH`.
    pub fn new(executable: impl Into<PathBuf>) -> Self {
        Self {
            executable: executable.into(),
        }
    }

    /// Read the configured unit and portfolio list, including an empty wallet.
    pub fn overview(&self) -> Result<Overview, Error> {
        let Reply::ShowConfig { settings } = self.run("showconfig", &["--unit", "--host"])? else {
            return Err(Error::InvalidResponse {
                command: "showconfig",
            });
        };
        let mut units = settings.iter().filter(|setting| setting.key == "unit");
        let unit = units
            .next()
            .and_then(|setting| setting.value.as_str())
            .filter(|unit| matches!(*unit, "btc" | "bch" | "bit" | "sat"))
            .filter(|_| units.next().is_none())
            .ok_or(Error::InvalidResponse {
                command: "showconfig",
            })?;
        let mut hosts = BTreeMap::new();
        let mut networks = Vec::new();
        for setting in &settings {
            if let Some(network) = setting.key.strip_prefix("host-") {
                let value = setting.value.as_str().filter(|value| !value.is_empty());
                if !valid_network(network)
                    || value.is_none()
                    || hosts.insert(network, value == Some("offline")).is_some()
                {
                    return Err(Error::InvalidResponse {
                        command: "showconfig",
                    });
                }
                if value != Some("none") {
                    networks.push(network.to_owned());
                }
            }
        }
        if networks.is_empty() {
            return Err(Error::InvalidResponse {
                command: "showconfig",
            });
        }

        let Reply::Portfolios { portfolios } = self.run("portfolios", &[])? else {
            return Err(Error::InvalidResponse {
                command: "portfolios",
            });
        };
        let mut wallets = BTreeMap::new();
        let mut fingerprints = BTreeMap::new();
        let mut seen = BTreeSet::new();
        if portfolios.iter().filter(|p| p.active).count() > 1
            || portfolios.iter().any(|p| {
                !seen.insert((p.wallet, p.portfolio))
                    || wallets
                        .insert(p.wallet, p.fingerprint)
                        .is_some_and(|fp| fp != p.fingerprint)
                    || fingerprints
                        .insert(p.fingerprint, p.wallet)
                        .is_some_and(|wallet| wallet != p.wallet)
            })
        {
            return Err(Error::InvalidResponse {
                command: "portfolios",
            });
        }
        for network in portfolios.iter().flat_map(|p| &p.networks) {
            if !network.valid_last_sync() {
                return Err(Error::InvalidResponse {
                    command: "portfolios",
                });
            }
            if !networks.contains(&network.network) {
                return Err(Error::InvalidResponse {
                    command: "showconfig",
                });
            }
        }

        Ok(Overview {
            unit: unit.to_owned(),
            networks,
            offline_networks: hosts
                .into_iter()
                .filter(|(_, offline)| *offline)
                .map(|(name, _)| name.to_owned())
                .collect(),
            portfolios,
        })
    }

    fn run_scoped<T: serde::de::DeserializeOwned>(
        &self,
        command: &'static str,
        scope: PortfolioScope,
        args: &[&str],
    ) -> Result<T, Error> {
        let options = scope.arguments();
        self.run_args(
            command,
            options
                .iter()
                .map(String::as_str)
                .chain(args.iter().copied()),
        )
    }

    fn run<T: serde::de::DeserializeOwned>(
        &self,
        command: &'static str,
        args: &[&str],
    ) -> Result<T, Error> {
        self.run_args(command, args)
    }

    fn run_args<T: serde::de::DeserializeOwned>(
        &self,
        command: &'static str,
        args: impl IntoIterator<Item = impl AsRef<std::ffi::OsStr>>,
    ) -> Result<T, Error> {
        self.run_json(command, args, &[]).map(|(answer, _)| answer)
    }

    // Edits put all positional text after --, including option-like labels.
    // Keep stderr for their notices, e.g. a lock that stops a pending payment.
    fn run_json<T: serde::de::DeserializeOwned>(
        &self,
        command: &'static str,
        args: impl IntoIterator<Item = impl AsRef<std::ffi::OsStr>>,
        words: &[&str],
    ) -> Result<(T, Vec<u8>), Error> {
        let mut process = Command::new(&self.executable);
        process.arg(command).args(args).arg("--json");
        if words.is_empty() {
            process.stderr(Stdio::null());
        } else {
            process.arg("--").args(words).stderr(Stdio::piped());
        }
        let output = process
            .stdin(Stdio::null())
            .stdout(Stdio::piped())
            .output()
            .map_err(|error| Error::Process {
                command,
                kind: error.kind(),
            })?;

        let code = output.status.code();
        if code == Some(1)
            && let Some(failure) = CommandFailure::decode(&output.stdout)
        {
            return Err(Error::Command { command, failure });
        }
        if !output.status.success() {
            return Err(Error::Exit { command, code });
        }
        let reply = serde_json::from_slice(&output.stdout)
            .map_err(|_| Error::InvalidResponse { command })?;
        Ok((reply, output.stderr))
    }
}
