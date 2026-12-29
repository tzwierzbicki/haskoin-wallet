use serde::{Deserialize, Deserializer};

use crate::directory::{ContactGroup, TagUsage};
use crate::{Address, AddressBalance, Coin, CoinBalance, Contact, Transaction};

/// A portfolio from the current listing. Only the fingerprint and portfolio
/// index identify it across wallet renumbering.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct Portfolio {
    #[serde(deserialize_with = "fingerprint")]
    pub fingerprint: u32,
    pub wallet: u64,
    pub portfolio: u64,
    pub name: String,
    pub description: String,
    pub active: bool,
    pub networks: Vec<Network>,
}

fn fingerprint<'de, D: Deserializer<'de>>(decoder: D) -> Result<u32, D::Error> {
    let text = String::deserialize(decoder)?;
    if text.len() != 8 || !text.bytes().all(|b| b.is_ascii_hexdigit()) {
        return Err(serde::de::Error::custom("Invalid wallet fingerprint"));
    }
    u32::from_str_radix(&text, 16).map_err(serde::de::Error::custom)
}

/// The stable wallet identity and numeric response identity of one portfolio.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct PortfolioScope {
    pub fingerprint: u32,
    pub wallet: u64,
    pub portfolio: u64,
}

impl From<&Portfolio> for PortfolioScope {
    fn from(portfolio: &Portfolio) -> Self {
        Self {
            fingerprint: portfolio.fingerprint,
            wallet: portfolio.wallet,
            portfolio: portfolio.portfolio,
        }
    }
}

impl PortfolioScope {
    pub(crate) fn reference(self) -> PortfolioRef {
        PortfolioRef {
            wallet: self.wallet,
            portfolio: self.portfolio,
        }
    }

    pub(crate) fn arguments(self) -> [String; 4] {
        [
            "--in-wallet".into(),
            format!("{:08x}", self.fingerprint),
            "--in-portfolio".into(),
            self.portfolio.to_string(),
        ]
    }
}

/// A portfolio's balance and address count on a visible network.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct Network {
    pub network: String,
    /// Account types available on this network; account public keys are discarded.
    #[serde(default, deserialize_with = "account_types")]
    pub accounts: Vec<String>,
    /// Whether a sync has ever finished on this network.
    pub synced: bool,
    /// Last successful sync of this portfolio on this network, if any.
    #[serde(rename = "lastsync", deserialize_with = "nullable")]
    pub last_sync: Option<LastSync>,
    pub balance: Balance,
    pub addresses: u64,
}

fn account_types<'de, D: Deserializer<'de>>(decoder: D) -> Result<Vec<String>, D::Error> {
    #[derive(Deserialize)]
    struct AccountType {
        #[serde(rename = "type")]
        kind: String,
    }
    let rows = Vec::<AccountType>::deserialize(decoder)?;
    let mut names = Vec::with_capacity(rows.len());
    for row in rows {
        if !matches!(row.kind.as_str(), "bip44" | "bip84") || names.contains(&row.kind) {
            return Err(serde::de::Error::custom("Invalid account types"));
        }
        names.push(row.kind);
    }
    Ok(names)
}

/// When the wallet last synced and the block it reached. Neither time is
/// the current server tip. A faulty computer clock can put them in any order.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct LastSync {
    pub time: String,
    pub block: String,
    pub height: u32,
    #[serde(rename = "blocktime")]
    pub block_time: String,
}

impl Network {
    pub(crate) fn valid_last_sync(&self) -> bool {
        match &self.last_sync {
            None => !self.synced,
            Some(sync) => {
                self.synced
                    && crate::valid_hash(&sync.block)
                    && utc_time(&sync.time)
                    && utc_time(&sync.block_time)
            }
        }
    }
}

// hw writes UTC to whole seconds. Allow clock skew and UTC leap seconds.
fn utc_time(text: &str) -> bool {
    let Some((date, clock)) = text.strip_suffix('Z').and_then(|s| s.split_once('T')) else {
        return false;
    };
    let mut parts = clock.split(':');
    let mut pair = || {
        parts
            .next()
            .filter(|s| s.len() == 2 && s.bytes().all(|b| b.is_ascii_digit()))
    };
    let (Some(hour), Some(minute), Some(second)) = (pair(), pair(), pair()) else {
        return false;
    };
    date.parse::<crate::Day>().is_ok()
        && parts.next().is_none()
        && hour < "24"
        && minute < "60"
        && (second < "60" || clock == "23:59:60")
}

/// Amounts in satoshis and the number of coins on a network.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct Balance {
    pub total: u64,
    pub spendable: u64,
    pub coins: u64,
    pub confirmed: u64,
    pub unconfirmed: u64,
}

/// The numeric identity of a portfolio in the wallet database.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq)]
pub struct PortfolioRef {
    pub wallet: u64,
    pub portfolio: u64,
}

impl From<&Portfolio> for PortfolioRef {
    fn from(portfolio: &Portfolio) -> Self {
        Self {
            wallet: portfolio.wallet,
            portfolio: portfolio.portfolio,
        }
    }
}

#[derive(Deserialize)]
#[serde(tag = "type")]
pub(crate) enum Reply {
    #[serde(rename = "contact")]
    Contact { network: String, contact: Contact },
    #[serde(rename = "contactdeleted")]
    ContactDeleted { network: String, contact: Contact },
    #[serde(rename = "tagrenamed")]
    TagRenamed { from: String, tag: TagUsage },
    #[serde(rename = "tagdeleted")]
    TagDeleted { tag: TagUsage },
    #[serde(rename = "labelledtxs")]
    LabelledTxs {
        edit: String,
        txs: Vec<HeldTransaction>,
    },
    #[serde(rename = "coin")]
    Coin {
        account: AddressAccount,
        coin: Box<Coin>,
    },
    #[serde(rename = "contacts")]
    Contacts { groups: Vec<ContactGroup> },
    #[serde(rename = "tags")]
    Tags { tags: Vec<TagUsage> },
    #[serde(rename = "showconfig")]
    ShowConfig { settings: Vec<Setting> },
    #[serde(rename = "portfolios")]
    Portfolios { portfolios: Vec<Portfolio> },
    #[serde(rename = "balances")]
    Balances { groups: Vec<BalanceGroup> },
    #[serde(rename = "coins")]
    Coins { groups: Vec<CoinGroup> },
    #[serde(rename = "addresses")]
    Addresses { groups: Vec<AddressGroup> },
    #[serde(rename = "address")]
    Address {
        account: AddressAccount,
        address: Box<ListedAddress>,
    },
    #[serde(rename = "pendingtxs")]
    PendingTxs { txs: Vec<HeldTransaction> },
}

#[derive(Deserialize)]
pub(crate) struct AddressAccount {
    #[serde(flatten)]
    pub portfolio: PortfolioRef,
    pub network: String,
    #[serde(rename = "type")]
    pub account_type: String,
}

#[derive(Deserialize)]
pub(crate) struct Setting {
    pub key: String,
    pub value: serde_json::Value,
}

#[derive(Deserialize)]
pub(crate) struct BalanceGroup {
    #[serde(flatten)]
    pub portfolio: PortfolioRef,
    pub network: String,
    pub synced: bool,
    pub total: CoinBalance,
}

#[derive(Deserialize)]
pub(crate) struct CoinGroup {
    #[serde(flatten)]
    pub portfolio: PortfolioRef,
    pub network: String,
    pub synced: bool,
    pub coins: Vec<Coin>,
}

#[derive(Deserialize)]
pub(crate) struct AddressGroup {
    #[serde(flatten)]
    pub portfolio: PortfolioRef,
    pub network: String,
    pub synced: bool,
    pub accounts: [AccountCounts; 1],
    pub addresses: Vec<ListedAddress>,
}

#[derive(Deserialize)]
pub(crate) struct AccountCounts {
    #[serde(rename = "type")]
    pub account_type: String,
    pub external: u64,
    pub internal: u64,
}

#[derive(Deserialize)]
pub(crate) struct ListedAddress {
    pub synced: bool,
    pub balance: AddressBalance,
    #[serde(flatten)]
    pub row: Address,
}

/// hw writes "type" last. An internally tagged enum makes Serde buffer
/// every preceding row as a generic tree before decoding any of them.
/// Decode the large history directly and check its type before using it.
#[derive(Deserialize)]
pub(crate) struct History {
    #[serde(rename = "type")]
    pub kind: String,
    pub groups: Vec<Group>,
}

#[derive(Deserialize)]
pub(crate) struct Group {
    #[serde(flatten)]
    pub portfolio: PortfolioRef,
    pub network: String,
    pub synced: bool,
    pub txs: Vec<ListedTransaction>,
}

#[derive(Deserialize)]
pub(crate) struct ListedTransaction {
    pub network: String,
    #[serde(deserialize_with = "nullable")]
    pub balance: Option<i64>,
    #[serde(flatten)]
    pub tx: Transaction,
}

#[derive(Deserialize)]
pub(crate) struct HeldTransaction {
    #[serde(flatten)]
    pub portfolio: PortfolioRef,
    pub network: String,
    pub tx: NetworkTransaction,
}

#[derive(Deserialize)]
pub(crate) struct NetworkTransaction {
    pub network: String,
    #[serde(flatten)]
    pub tx: Transaction,
}

// These fields must appear in the JSON even when their value is null.
pub(crate) fn nullable<'de, D, T>(deserializer: D) -> Result<Option<T>, D::Error>
where
    D: Deserializer<'de>,
    T: Deserialize<'de>,
{
    Option::deserialize(deserializer)
}
