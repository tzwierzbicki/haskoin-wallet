//! Issued addresses. Reading either chain never asks hw for a new address.

use std::collections::HashSet;

use serde::Deserialize;

use crate::{
    Client, Error, PortfolioScope, Tag, valid_network,
    wire::{AddressGroup, ListedAddress, Reply},
};

/// One address of the requested portfolio. The account type distinguishes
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
        if !valid_kind(&self.network, &account.account_type) {
            return false;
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

fn valid_kind(network: &str, kind: &str) -> bool {
    kind == "bip44" || (kind == "bip84" && !network.starts_with("bch"))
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
    /// Read the configured network and account type for Receive preselection.
    /// The caller checks these defaults against the selected portfolio's accounts.
    pub fn receiving_defaults(&self) -> Result<(String, String), Error> {
        let invalid = Error::InvalidResponse {
            command: "showconfig",
        };
        let Reply::ShowConfig { settings } = self.run("showconfig", &["--network", "--type"])?
        else {
            return Err(invalid);
        };
        let mut network = None;
        let mut kind = None;
        for setting in settings {
            let slot = match setting.key.as_str() {
                "default-network" => &mut network,
                "default-type" => &mut kind,
                _ => continue,
            };
            let Some(value) = setting.value.as_str().filter(|s| valid_network(s)) else {
                return Err(invalid);
            };
            if setting.key == "default-type" && !matches!(value, "bip44" | "bip84") {
                return Err(invalid);
            }
            if slot.replace(value.to_owned()).is_some() {
                return Err(invalid);
            }
        }
        match (network, kind) {
            (Some(network), Some(kind)) => Ok((network, kind)),
            _ => Err(invalid),
        }
    }

    /// Read the latest issued receiving address. This never issues an address,
    /// and a portfolio without one has the ordinary empty result.
    pub fn latest_receiving(
        &self,
        requested: PortfolioScope,
        network: &str,
        kind: &str,
    ) -> Result<Option<Address>, Error> {
        if !valid_network(network) {
            return Err(Error::InvalidNetwork);
        }
        if !valid_kind(network, kind) {
            return Err(Error::InvalidAccountType);
        }
        let invalid = Error::InvalidResponse {
            command: "addresses",
        };
        let Reply::Addresses { mut groups } = self.run_scoped(
            "addresses",
            requested,
            &[
                "--network",
                network,
                "--type",
                kind,
                "--max",
                "1",
                "--no-reverse",
            ],
        )?
        else {
            return Err(invalid);
        };
        let Some(mut group) = groups.pop() else {
            return Ok(None);
        };
        if !groups.is_empty()
            || group.portfolio != requested.reference()
            || group.network != network
            || group.accounts[0].account_type != kind
            || group.addresses.len() > 1
            || !group.valid_chain(false)
        {
            return Err(invalid);
        }
        Ok(group.addresses.pop().map(ListedAddress::into_address))
    }

    /// Issue exactly one receiving address on an explicit user request. A failure
    /// is returned directly: never retry an issuing command automatically.
    pub fn receive(
        &self,
        requested: PortfolioScope,
        network: &str,
        kind: &str,
    ) -> Result<Address, Error> {
        if !valid_network(network) {
            return Err(Error::InvalidNetwork);
        }
        if !valid_kind(network, kind) {
            return Err(Error::InvalidAccountType);
        }
        let invalid = Error::InvalidResponse { command: "receive" };
        let Reply::Address { account, address } = self.run_scoped(
            "receive",
            requested,
            &["--network", network, "--type", kind],
        )?
        else {
            return Err(invalid);
        };
        if account.portfolio != requested.reference()
            || account.network != network
            || account.account_type != kind
            || !address.valid_receiving(network, kind)
        {
            return Err(invalid);
        }
        Ok((*address).into_address())
    }

    /// Read the receiving or change addresses of each account in wallet order.
    pub fn addresses(
        &self,
        requested: PortfolioScope,
        network: &str,
        change: bool,
    ) -> Result<Vec<Address>, Error> {
        if !valid_network(network) {
            return Err(Error::InvalidNetwork);
        }
        let mut args = vec!["--network", network];
        if change {
            args.push("--change");
        }
        let invalid = Error::InvalidResponse {
            command: "addresses",
        };
        let Reply::Addresses { groups } = self.run_scoped("addresses", requested, &args)? else {
            return Err(invalid);
        };
        let mut accounts = HashSet::new();
        let mut seen = HashSet::new();
        for group in &groups {
            let [account] = &group.accounts;
            if group.portfolio != requested.reference()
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
        Ok(groups
            .into_iter()
            .flat_map(|group| group.addresses)
            .map(ListedAddress::into_address)
            .collect())
    }
}

impl ListedAddress {
    fn valid_receiving(&self, network: &str, kind: &str) -> bool {
        let row = &self.row;
        row.account_type == kind
            && !row.internal
            && row.derivation == format!("/0/{}", row.index)
            && plain_address(network, &row.address)
            && self.balance.spendable <= self.balance.total
    }

    fn into_address(self) -> Address {
        Address {
            balance: self.synced.then_some(self.balance),
            ..self.row
        }
    }
}
