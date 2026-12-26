//! Balances and coins belong to the active portfolio. The wallet decides
//! spendability, including for unconfirmed change and pending replacements.

use std::collections::{BTreeMap, HashSet};

use serde::Deserialize;

use crate::{
    BlockRef, Client, Error, OutPoint, PortfolioRef, Tag, valid_network,
    wire::{Reply, nullable},
};

/// Network totals in satoshis. Each unspendable coin contributes to one reason.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq)]
pub struct CoinBalance {
    pub total: u64,
    pub spendable: u64,
    pub unspendable: u64,
    #[serde(rename = "lockedbytx")]
    pub locked_by_tx: u64,
    #[serde(rename = "lockedbyuser")]
    pub locked_by_user: u64,
    #[serde(rename = "lockedbytag")]
    pub locked_by_tag: u64,
    #[serde(rename = "lockedbytokens")]
    pub locked_by_tokens: u64,
    #[serde(rename = "notspendableyet")]
    pub not_spendable_yet: u64,
}

impl CoinBalance {
    fn is_consistent(&self) -> bool {
        let reasons = [
            self.locked_by_tx,
            self.locked_by_user,
            self.locked_by_tag,
            self.locked_by_tokens,
            self.not_spendable_yet,
        ];
        self.total.checked_sub(self.spendable) == Some(self.unspendable)
            && reasons.into_iter().try_fold(0, u64::checked_add) == Some(self.unspendable)
    }
}

/// The first applicable lock according to the wallet.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq)]
#[serde(rename_all = "lowercase")]
pub enum CoinLock {
    Transaction,
    Replacement,
    User,
    Tag,
    Tokens,
}

/// An unspent transaction output with the labels and tags that identify it.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct Coin {
    pub outpoint: OutPoint,
    pub address: String,
    pub value: u64,
    pub block: BlockRef,
    pub confirmations: u64,
    #[serde(deserialize_with = "nullable")]
    pub lock: Option<CoinLock>,
    /// The pending payment's displayed hash, signed or unsigned.
    #[serde(rename = "lockedby", deserialize_with = "nullable")]
    pub locked_by: Option<String>,
    pub spendable: bool,
    pub immature: bool,
    #[serde(rename = "txlabel")]
    pub tx_label: String,
    #[serde(rename = "addresslabel")]
    pub address_label: String,
    #[serde(rename = "addresstags")]
    pub address_tags: Vec<Tag>,
    pub change: bool,
    #[serde(deserialize_with = "nullable")]
    pub path: Option<String>,
    #[serde(rename = "type", deserialize_with = "nullable")]
    pub account_type: Option<String>,
    #[serde(deserialize_with = "nullable")]
    pub time: Option<String>,
}

impl Coin {
    fn is_consistent(&self) -> bool {
        let held = matches!(
            self.lock,
            Some(CoinLock::Transaction | CoinLock::Replacement)
        );
        !self.address.is_empty()
            && valid_hash(&self.outpoint.txid)
            && self.path.is_some() == self.account_type.is_some()
            && (!self.spendable || (self.lock.is_none() && !self.immature))
            && held == self.locked_by.is_some()
            && self.locked_by.as_deref().is_none_or(valid_hash)
    }
}

fn valid_hash(hash: &str) -> bool {
    hash.len() == 64 && hash.bytes().all(|byte| byte.is_ascii_hexdigit())
}

impl Client {
    /// Read the breakdown for every listed, synced network. A synced network
    /// with no coins can be absent, so consult the portfolio for sync status.
    pub fn balances(
        &self,
        wallet: u64,
        portfolio: u64,
    ) -> Result<BTreeMap<String, CoinBalance>, Error> {
        let requested = PortfolioRef { wallet, portfolio };
        self.require_active(requested)?;
        let invalid = Error::InvalidResponse {
            command: "balances",
        };
        let Reply::Balances { groups } = self.run("balances", &[])? else {
            return Err(invalid);
        };
        let mut balances = BTreeMap::new();
        let mut seen = HashSet::new();
        for group in &groups {
            if group.portfolio != requested
                || !valid_network(&group.network)
                || !seen.insert(&group.network)
                || !group.total.is_consistent()
            {
                return Err(invalid);
            }
            if group.synced {
                balances.insert(group.network.clone(), group.total.clone());
            }
        }
        self.require_active(requested)?;
        Ok(balances)
    }

    /// Keep the order supplied by hw. An explicit never-synced response
    /// cannot stand in for an empty list of known coins.
    pub fn coins(&self, wallet: u64, portfolio: u64, network: &str) -> Result<Vec<Coin>, Error> {
        if !valid_network(network) {
            return Err(Error::InvalidNetwork);
        }
        let requested = PortfolioRef { wallet, portfolio };
        self.require_active(requested)?;
        let invalid = Error::InvalidResponse { command: "coins" };
        let Reply::Coins { mut groups } = self.run("coins", &["--network", network])? else {
            return Err(invalid);
        };
        let coins = if let Some(group) = groups.pop() {
            if !groups.is_empty()
                || group.portfolio != requested
                || group.network != network
                || !group.synced
            {
                return Err(invalid);
            }
            group.coins
        } else {
            Vec::new()
        };
        let mut seen = HashSet::new();
        for coin in &coins {
            if !coin.is_consistent() || !seen.insert((&coin.outpoint.txid, coin.outpoint.index)) {
                return Err(invalid);
            }
        }
        self.require_active(requested)?;
        Ok(coins)
    }
}
