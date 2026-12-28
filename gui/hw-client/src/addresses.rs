//! Issued addresses. Reading either chain never asks hw for a new address.

use std::collections::HashSet;

use serde::Deserialize;

use crate::{
    Client, Error, PortfolioRef, Tag, valid_network,
    wire::{AddressGroup, Reply},
};

/// One address of the active portfolio. The account type distinguishes
/// addresses with the same derivation in different accounts.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct Address {
    pub address: String,
    pub label: String,
    #[serde(rename = "type")]
    pub account_type: String,
    pub derivation: String,
    pub index: u64,
    pub internal: bool,
    pub created: String,
    pub tags: Vec<Tag>,
    /// Unknown until the network has synced, including the transaction count.
    #[serde(skip)]
    pub balance: Option<AddressBalance>,
}

/// Amounts in satoshis. The store's confirmed and unconfirmed amounts can
/// differ from the wallet's coin total if a payment arrives during sync.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct AddressBalance {
    pub txs: u64,
    pub coins: u64,
    pub received: u64,
    pub total: u64,
    pub spendable: u64,
    pub confirmed: u64,
    pub unconfirmed: u64,
}

impl AddressGroup {
    fn valid_chain(&self, change: bool) -> bool {
        let [account] = &self.accounts;
        match account.account_type.as_str() {
            "bip44" => (),
            "bip84" if !self.network.starts_with("bch") => (),
            _ => return false,
        }
        // A skipped BIP32 child advances the counter without adding a row.
        let limit = if change {
            account.internal
        } else {
            account.external
        };
        let mut indices = HashSet::new();
        self.addresses.iter().all(|entry| {
            let row = &entry.row;
            row.account_type == account.account_type
                && row.internal == change
                && row.derivation == format!("/{}/{}", u8::from(change), row.index)
                && row.index < limit
                && indices.insert(row.index)
                && plain_address(&self.network, &row.address)
                && entry.synced == self.synced
                && entry.balance.spendable <= entry.balance.total
        })
    }
}

// Copy and QR require the plain address from hw. Keep CashAddr prefixes,
// but reject added payment instructions or whitespace.
pub(crate) fn plain_address(network: &str, address: &str) -> bool {
    let payload = match network {
        "bch" => address.strip_prefix("bitcoincash:"),
        "bchtest3" | "bchtest4" => address.strip_prefix("bchtest:"),
        "bchreg" => address.strip_prefix("bchreg:"),
        _ => Some(address),
    };
    payload.is_some_and(|s| !s.is_empty() && s.bytes().all(|b| b.is_ascii_alphanumeric()))
}

impl Client {
    /// Read the receiving or change addresses of each account in wallet order.
    pub fn addresses(
        &self,
        wallet: u64,
        portfolio: u64,
        network: &str,
        change: bool,
    ) -> Result<Vec<Address>, Error> {
        if !valid_network(network) {
            return Err(Error::InvalidNetwork);
        }
        let requested = PortfolioRef { wallet, portfolio };
        self.require_active(requested)?;
        let mut args = vec!["--network", network];
        if change {
            args.push("--change");
        }
        let invalid = Error::InvalidResponse {
            command: "addresses",
        };
        let Reply::Addresses { groups } = self.run("addresses", &args)? else {
            return Err(invalid);
        };
        let mut accounts = HashSet::new();
        let mut seen = HashSet::new();
        for group in &groups {
            let [account] = &group.accounts;
            if group.portfolio != requested
                || group.network != network
                || group.synced != groups[0].synced
                || !accounts.insert(&account.account_type)
                || !group.valid_chain(change)
                || group
                    .addresses
                    .iter()
                    .any(|entry| !seen.insert(&entry.row.address))
            {
                return Err(invalid);
            }
        }
        self.require_active(requested)?;
        Ok(groups
            .into_iter()
            .flat_map(|group| group.addresses)
            .map(|entry| Address {
                balance: entry.synced.then_some(entry.balance),
                ..entry.row
            })
            .collect())
    }
}
