use serde::{Deserialize, Deserializer, de::IgnoredAny};

use crate::directory::{ContactGroup, TagUsage};
use crate::{Address, AddressBalance, Coin, CoinBalance, Transaction};

/// A portfolio, identified by its wallet and portfolio numbers.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct Portfolio {
    pub wallet: u64,
    pub portfolio: u64,
    pub name: String,
    pub description: String,
    pub active: bool,
    pub networks: Vec<Network>,
}

/// A portfolio's balance and address count on a visible network.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct Network {
    pub network: String,
    /// Whether a sync has ever finished on this network.
    pub synced: bool,
    pub balance: Balance,
    pub addresses: u64,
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
    #[serde(rename = "contacts")]
    Contacts { groups: Vec<ContactGroup> },
    #[serde(rename = "tags")]
    Tags { tags: Vec<TagUsage> },
    #[serde(rename = "showconfig")]
    ShowConfig {
        settings: Vec<Setting>,
        #[serde(deserialize_with = "nullable")]
        activeportfolio: Option<PortfolioRef>,
    },
    #[serde(rename = "portfolios")]
    Portfolios { portfolios: Vec<Portfolio> },
    #[serde(rename = "balances")]
    Balances { groups: Vec<BalanceGroup> },
    #[serde(rename = "coins")]
    Coins { groups: Vec<CoinGroup> },
    #[serde(rename = "addresses")]
    Addresses { groups: Vec<AddressGroup> },
    #[serde(rename = "pendingtxs")]
    PendingTxs { txs: Vec<HeldTransaction> },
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
pub(crate) struct Failure {
    #[serde(rename = "type")]
    pub kind: String,
    #[serde(rename = "error")]
    _error: IgnoredAny,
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
