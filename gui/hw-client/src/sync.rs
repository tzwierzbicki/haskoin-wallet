//! Interactive sync and the final answer of `hw sync --json`, including partial results.

#[cfg(unix)]
mod events;
#[cfg(unix)]
mod process;

#[cfg(unix)]
pub use events::{Progress, ScanQuestion, SyncEvent, SyncStep};
#[cfg(unix)]
pub use process::SyncControl;

use std::{collections::HashSet, fmt};

use serde::{Deserialize, de::IgnoredAny};

use crate::{
    Balance, CommandFailure, Error, FailedNetwork, OutPoint, failure::message, valid_hash,
    valid_network,
};

/// The committed results and the networks left out of a sync.
pub struct SyncResult {
    pub synced: Vec<SyncedPool>,
    pub failed: Vec<FailedNetwork>,
    /// Networks that have no server configured.
    pub skipped: Vec<String>,
    /// Contacts whose addresses belong to a wallet.
    pub contacts_held: usize,
}

impl fmt::Debug for SyncResult {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("SyncResult")
            .field("synced", &self.synced.len())
            .field("failed", &self.failed.len())
            .field("skipped", &self.skipped.len())
            .field("contacts_held", &self.contacts_held)
            .finish()
    }
}

/// What a sync did for one portfolio on one network.
#[derive(Deserialize)]
pub struct SyncedPool {
    pub wallet: u64,
    pub portfolio: u64,
    pub network: String,
    #[serde(rename = "bestheight")]
    pub best_height: u32,
    pub balance: Balance,
    #[serde(rename = "txupdates")]
    pub tx_updates: u64,
    #[serde(rename = "coinupdates")]
    pub coin_updates: u64,
    pub discovered: u64,
    pub rebroadcast: u64,
    pub conflicted: u64,
    #[serde(rename = "locksmoved")]
    pub locks_moved: Vec<MovedLock>,
    /// Values in satoshis of newly found coins that hold CashTokens.
    #[serde(rename = "tokencoins")]
    pub token_coins: Vec<u64>,
    /// Transactions the store refused to publish again.
    #[serde(rename = "notpublished")]
    pub not_published: Vec<RebroadcastIssue>,
    /// Transactions sent again that the store has yet to list.
    #[serde(rename = "notlisted")]
    pub not_listed: Vec<RebroadcastIssue>,
}

/// A user lock followed a coin to its replacement.
#[derive(Deserialize)]
pub struct MovedLock {
    pub from: OutPoint,
    pub to: OutPoint,
}

/// The fate of a transaction that a sync tried to send again.
#[derive(Deserialize)]
pub struct RebroadcastIssue {
    pub txid: String,
    #[serde(rename = "reason", deserialize_with = "message")]
    message: String,
}

impl RebroadcastIssue {
    /// The `hw` sentence. Treat it as untrusted plain text and keep it out of logs.
    pub fn message(&self) -> &str {
        &self.message
    }
}

#[derive(Deserialize)]
struct HeldContacts {
    contacts: Vec<IgnoredAny>,
}

#[derive(Deserialize)]
#[serde(tag = "type", rename_all = "lowercase")]
enum Reply {
    Sync {
        #[serde(rename = "syncres")]
        synced: Vec<SyncedPool>,
        #[serde(rename = "notsynced")]
        failed: Vec<FailedNetwork>,
        #[serde(rename = "notserved")]
        skipped: Vec<String>,
        #[serde(rename = "contactsheld")]
        contacts_held: Vec<HeldContacts>,
    },
}

impl SyncResult {
    /// Read stdout together with the process exit code. Exit 1 can carry committed pools.
    /// An interrupted process gives an exit error. Refresh to learn the wallet state.
    pub fn decode(code: Option<i32>, stdout: &[u8]) -> Result<Self, Error> {
        const COMMAND: &str = "sync";
        if !matches!(code, Some(0 | 1))
            || (code == Some(1) && stdout.iter().all(u8::is_ascii_whitespace))
        {
            return Err(Error::Exit {
                command: COMMAND,
                code,
            });
        }
        if code == Some(1)
            && let Some(failure) = CommandFailure::decode(stdout)
        {
            return Err(Error::Command {
                command: COMMAND,
                failure,
            });
        }

        let invalid = || Error::InvalidResponse { command: COMMAND };
        let Reply::Sync {
            synced,
            failed,
            skipped,
            contacts_held,
        } = serde_json::from_slice(stdout).map_err(|_| invalid())?;
        let result = Self {
            synced,
            failed,
            skipped,
            contacts_held: contacts_held.iter().map(|group| group.contacts.len()).sum(),
        };
        if code != Some(i32::from(!result.failed.is_empty())) || !result.is_consistent() {
            return Err(invalid());
        }
        Ok(result)
    }

    fn is_consistent(&self) -> bool {
        let mut skipped = HashSet::new();
        let mut failed = HashSet::new();
        let mut pools = HashSet::new();
        self.skipped
            .iter()
            .map(String::as_str)
            .all(|network| valid_network(network) && skipped.insert(network))
            && self
                .failed
                .iter()
                .map(FailedNetwork::network)
                .all(|network| !skipped.contains(network) && failed.insert(network))
            && self.synced.iter().all(|pool| {
                // A later pool can fail after an earlier pool on the same network synced.
                valid_network(&pool.network)
                    && !skipped.contains(pool.network.as_str())
                    && pools.insert((pool.wallet, pool.portfolio, pool.network.as_str()))
                    && pool.has_valid_ids()
            })
    }
}

impl SyncedPool {
    fn has_valid_ids(&self) -> bool {
        self.locks_moved
            .iter()
            .all(|lock| valid_hash(&lock.from.txid) && valid_hash(&lock.to.txid))
            && self
                .not_published
                .iter()
                .chain(&self.not_listed)
                .all(|issue| valid_hash(&issue.txid))
    }
}
