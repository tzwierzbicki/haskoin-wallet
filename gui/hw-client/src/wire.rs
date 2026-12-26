use serde::{Deserialize, Deserializer, de::IgnoredAny};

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

/// A transaction as seen by its portfolio, with all amounts in satoshis.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct Transaction {
    #[serde(deserialize_with = "nullable")]
    pub txid: Option<String>,
    pub amount: i64,
    /// The balance after this row, absent for pending and dead transactions.
    #[serde(skip)]
    pub balance: Option<i64>,
    pub label: String,
    #[serde(deserialize_with = "nullable")]
    pub time: Option<String>,
    pub confirmations: u64,
    pub dead: bool,
    #[serde(deserialize_with = "nullable")]
    pub pending: Option<Pending>,
    pub fee: u64,
    pub size: u64,
    pub tags: Vec<Tag>,
    #[serde(rename = "type")]
    pub direction: String,
}

/// The state and unsigned identity of a transaction in preparation.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct Pending {
    pub nosighash: String,
    pub signed: bool,
    pub online: bool,
    pub conflicted: bool,
    #[serde(deserialize_with = "nullable")]
    pub created: Option<String>,
}

/// A tag attached to a transaction.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct Tag {
    pub name: String,
}

#[derive(Clone, Copy, Deserialize, Eq, PartialEq)]
pub(crate) struct PortfolioRef {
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
    #[serde(rename = "error")]
    Error {
        #[serde(rename = "error")]
        _error: IgnoredAny,
    },
    #[serde(rename = "showconfig")]
    ShowConfig {
        settings: Vec<Setting>,
        #[serde(deserialize_with = "nullable")]
        activeportfolio: Option<PortfolioRef>,
    },
    #[serde(rename = "portfolios")]
    Portfolios { portfolios: Vec<Portfolio> },
    #[serde(rename = "txs")]
    Txs { groups: Vec<Group> },
    #[serde(rename = "pendingtxs")]
    PendingTxs { txs: Vec<HeldTransaction> },
}

#[derive(Deserialize)]
pub(crate) struct Setting {
    pub key: String,
    pub value: serde_json::Value,
}

#[derive(Deserialize)]
pub(crate) struct Group {
    #[serde(flatten)]
    pub portfolio: PortfolioRef,
    pub network: String,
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
fn nullable<'de, D, T>(deserializer: D) -> Result<Option<T>, D::Error>
where
    D: Deserializer<'de>,
    T: Deserialize<'de>,
{
    Option::deserialize(deserializer)
}
