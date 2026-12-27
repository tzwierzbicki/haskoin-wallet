//! Read-only access to the JSON commands of `hw`.
//!
//! The client runs the given executable with the caller's environment. Use a
//! worker thread for these blocking calls. Each call waits for its subprocess
//! to exit, and a ledger read loads the complete transaction history in memory.

mod addresses;
mod holdings;
mod transaction;
mod wire;

use std::fmt;
use std::io;
use std::path::PathBuf;
use std::process::{Command, Stdio};

pub use addresses::{Address, AddressBalance};
pub use holdings::{Coin, CoinBalance, CoinLock};
pub use transaction::{
    BlockRef, CoinHold, Contact, NonstandardInput, NonstandardOutput, OtherPortfolio, OutPoint,
    OwnInput, OwnOutput, PastGap, Pending, Rival, Spender, Tag, Transaction,
};
pub use wire::{Balance, Network, Portfolio, PortfolioRef};
use wire::{Failure, History, Reply};

/// A wallet read that could not be completed. Its details are safe to display.
#[derive(Debug)]
pub enum Error {
    /// The process could not be started or its output could not be collected.
    Process {
        command: &'static str,
        kind: io::ErrorKind,
    },
    /// `hw` reported a command error.
    Command { command: &'static str },
    /// `hw` exited unsuccessfully without a command error.
    Exit {
        command: &'static str,
        code: Option<i32>,
    },
    /// The result did not match the requested command or transaction scope.
    InvalidResponse { command: &'static str },
    /// The network name is not a valid command argument.
    InvalidNetwork,
    /// The active portfolio no longer matches the one expected by the caller.
    ActivePortfolioChanged,
}

impl fmt::Display for Error {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Process { command, kind } => write!(out, "Could not run hw {command} ({kind})."),
            Self::Command { command } => write!(out, "hw {command} reported an error."),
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
            Self::ActivePortfolioChanged => out.write_str("The active portfolio changed."),
        }
    }
}

impl std::error::Error for Error {}

/// The configured amount unit and the portfolios visible to `hw`.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Overview {
    pub unit: String,
    pub portfolios: Vec<Portfolio>,
}

/// Runs the read commands with closed standard input and reads their JSON.
#[derive(Clone)]
pub struct Client {
    executable: PathBuf,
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
        let Reply::ShowConfig {
            settings,
            activeportfolio,
        } = self.run("showconfig", &["--unit", "--portfolio"])?
        else {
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

        let Reply::Portfolios { portfolios } = self.run("portfolios", &[])? else {
            return Err(Error::InvalidResponse {
                command: "portfolios",
            });
        };
        let mut active = portfolios.iter().filter(|portfolio| portfolio.active);
        if active.next().map(PortfolioRef::from) != activeportfolio || active.next().is_some() {
            return Err(Error::ActivePortfolioChanged);
        }

        Ok(Overview {
            unit: unit.to_owned(),
            portfolios,
        })
    }

    /// Read the requested active portfolio's pending rows followed by its
    /// transaction history, keeping the order and running balances from `hw`.
    /// The CLI provides each response independently, so the active portfolio
    /// is checked on both sides of the two listings.
    pub fn transactions(
        &self,
        wallet: u64,
        portfolio: u64,
        network: &str,
    ) -> Result<Vec<Transaction>, Error> {
        if !valid_network(network) {
            return Err(Error::InvalidNetwork);
        }
        let requested = PortfolioRef { wallet, portfolio };
        self.require_active(requested)?;

        let History { kind, groups } = self.run("txs", &["--network", network])?;
        if kind != "txs" {
            return Err(Error::InvalidResponse { command: "txs" });
        }
        let mut history = Vec::with_capacity(groups.iter().map(|g| g.txs.len()).sum());
        for group in groups {
            if group.portfolio != requested || group.network != network || !group.synced {
                return Err(Error::InvalidResponse { command: "txs" });
            }
            for mut row in group.txs {
                if row.network != network
                    || row.tx.pending.is_some()
                    || row.tx.txid.is_none()
                    || !row.tx.has_valid_outputs()
                {
                    return Err(Error::InvalidResponse { command: "txs" });
                }
                row.tx.balance = row.balance;
                history.push(row.tx);
            }
        }

        let Reply::PendingTxs { txs } = self.run("pendingtxs", &["--network", network])? else {
            return Err(Error::InvalidResponse {
                command: "pendingtxs",
            });
        };
        let mut pending = Vec::new();
        for row in txs {
            if row.portfolio != requested || row.network != network {
                continue;
            }
            if row.tx.network != network
                || row.tx.tx.pending.is_none()
                || !row.tx.tx.has_valid_outputs()
            {
                return Err(Error::InvalidResponse {
                    command: "pendingtxs",
                });
            }
            pending.push(row.tx.tx);
        }
        self.require_active(requested)?;
        if pending.is_empty() {
            return Ok(history);
        }
        pending.extend(history);
        Ok(pending)
    }

    fn require_active(&self, requested: PortfolioRef) -> Result<(), Error> {
        match self.run("showconfig", &["--portfolio"])? {
            Reply::ShowConfig {
                activeportfolio: Some(active),
                ..
            } if active == requested => Ok(()),
            Reply::ShowConfig { .. } => Err(Error::ActivePortfolioChanged),
            _ => Err(Error::InvalidResponse {
                command: "showconfig",
            }),
        }
    }

    fn run<T: serde::de::DeserializeOwned>(
        &self,
        command: &'static str,
        args: &[&str],
    ) -> Result<T, Error> {
        let output = Command::new(&self.executable)
            .arg(command)
            .args(args)
            .arg("--json")
            .stdin(Stdio::null())
            .stdout(Stdio::piped())
            .stderr(Stdio::null())
            .output()
            .map_err(|error| Error::Process {
                command,
                kind: error.kind(),
            })?;

        let reply = serde_json::from_slice(&output.stdout);
        if reply.is_err()
            && serde_json::from_slice::<Failure>(&output.stdout)
                .is_ok_and(|failure| failure.kind == "error")
        {
            return Err(Error::Command { command });
        }
        if !output.status.success() {
            return Err(Error::Exit {
                command,
                code: output.status.code(),
            });
        }
        reply.map_err(|_| Error::InvalidResponse { command })
    }
}
