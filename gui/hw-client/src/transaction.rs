//! The transaction fields shared by the listings and the transaction view.

use std::collections::BTreeMap;

use serde::Deserialize;

use crate::wire::{PortfolioRef, nullable};

/// A transaction as seen by its portfolio, with all amounts in satoshis.
#[derive(Clone, Debug, Deserialize, PartialEq)]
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
    pub block: Option<BlockRef>,
    /// The fee rate reported by hw in satoshis per virtual byte.
    #[serde(rename = "feebyte")]
    pub fee_rate: Option<f64>,
    #[serde(rename = "changeinfee")]
    pub change_in_fee: Option<u64>,
    #[serde(rename = "locktime")]
    pub lock_time: Option<u32>,
    pub version: Option<u32>,
    #[serde(default)]
    pub sequences: Vec<u32>,
    #[serde(default, rename = "types")]
    pub account_types: Vec<String>,
    #[serde(default, rename = "myinputs")]
    pub own_inputs: BTreeMap<String, OwnInput>,
    #[serde(default, rename = "myoutputs")]
    pub own_outputs: BTreeMap<String, OwnOutput>,
    #[serde(default, rename = "otherinputs")]
    pub other_inputs: BTreeMap<String, u64>,
    #[serde(default, rename = "otheroutputs")]
    pub other_outputs: BTreeMap<String, u64>,
    /// Amounts in transaction order for each address paid more than once.
    #[serde(default, rename = "repeatedoutputs")]
    pub repeated_outputs: BTreeMap<String, Vec<u64>>,
    #[serde(default, rename = "nonstdinputs")]
    pub nonstandard_inputs: Vec<NonstandardInput>,
    #[serde(default, rename = "nonstdoutputs")]
    pub nonstandard_outputs: Vec<NonstandardOutput>,
    /// Labels of the transactions that paid the coins being spent, by txid.
    #[serde(default, rename = "inputlabels")]
    pub input_labels: BTreeMap<String, String>,
    #[serde(default, rename = "otherportfolios")]
    pub other_portfolios: BTreeMap<String, OtherPortfolio>,
    #[serde(default)]
    pub contacts: BTreeMap<String, Contact>,
    #[serde(default, rename = "addresstags")]
    pub address_tags: BTreeMap<String, Vec<Tag>>,
    /// Address tags selected by the listing's filter.
    #[serde(default, rename = "keptaddresstags")]
    pub kept_address_tags: Vec<String>,
    #[serde(default, rename = "pastgap")]
    pub past_gap: Vec<PastGap>,
    #[serde(default)]
    pub rivals: Vec<Rival>,
    /// IDs of the transactions that replaced this transaction.
    #[serde(default, rename = "replacedby")]
    pub replaced_by: Vec<String>,
}

impl Transaction {
    /// The individual outputs to an address from the own or other output map.
    /// The reported total describes one output when hw lists no breakdown.
    pub fn output_amounts<'a>(&'a self, address: &str, total: &'a u64) -> &'a [u64] {
        self.repeated_outputs
            .get(address)
            .map_or_else(|| std::slice::from_ref(total), Vec::as_slice)
    }

    pub(crate) fn has_valid_outputs(&self) -> bool {
        self.has_valid_change() && self.has_valid_output_breakdown()
    }

    // Only check consistency. Choosing the change address belongs to hw.
    fn has_valid_change(&self) -> bool {
        let mut change = self
            .own_outputs
            .iter()
            .filter(|(_, output)| output.change == Some(true));
        let Some((address, _)) = change.next() else {
            return true;
        };
        matches!(self.direction.as_str(), "outgoing" | "internal")
            && change.next().is_none()
            && !self.repeated_outputs.contains_key(address)
            && (self.own_outputs.len() > 1 || !self.other_outputs.is_empty())
    }

    fn has_valid_output_breakdown(&self) -> bool {
        self.repeated_outputs.iter().all(|(address, amounts)| {
            if address.is_empty() || amounts.len() < 2 {
                return false;
            }
            let total = match (
                self.own_outputs.get(address),
                self.other_outputs.get(address),
            ) {
                (Some(output), None) => Some(output.value),
                (None, Some(&value)) => Some(value),
                _ => return false,
            };
            amounts
                .iter()
                .try_fold(0_u64, |sum, &amount| sum.checked_add(amount))
                == total
        })
    }
}

/// The transaction's position in a block or its mempool timestamp.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
#[serde(untagged)]
pub enum BlockRef {
    Confirmed {
        height: u32,
        position: u32,
    },
    /// hw uses a timestamp of zero while a transaction is in preparation.
    Mempool {
        mempool: u64,
    },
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
    /// IDs of the transactions that this pending transaction replaces.
    #[serde(default)]
    pub replaces: Vec<String>,
}

/// A tag and the colour hw assigns to it, if any.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct Tag {
    pub name: String,
    pub color: Option<String>,
}

/// An address of the active portfolio and the coins spent from it.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct OwnInput {
    pub value: u64,
    pub path: String,
    #[serde(rename = "type")]
    pub account_type: String,
    pub label: String,
    pub outpoints: Vec<OutPoint>,
}

/// An address of the active portfolio and the total it received.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct OwnOutput {
    pub value: u64,
    /// True for change, false for a recipient, absent when hw gives no role.
    #[serde(default, deserialize_with = "change_flag")]
    pub change: Option<bool>,
    pub path: String,
    #[serde(rename = "type")]
    pub account_type: String,
    pub label: String,
}

// Older answers omit this key. An explicit null is a malformed role.
fn change_flag<'de, D: serde::Deserializer<'de>>(d: D) -> Result<Option<bool>, D::Error> {
    bool::deserialize(d).map(Some)
}

/// The transaction ID and output index of a spent or held coin.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct OutPoint {
    pub txid: String,
    pub index: u32,
}

/// An input without a standard address, including a coinbase input.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct NonstandardInput {
    pub coinbase: bool,
    pub txid: String,
    pub output: u32,
    #[serde(rename = "sigscript")]
    pub script: String,
    pub sequence: u32,
    #[serde(rename = "pkscript")]
    pub previous_script: Option<String>,
    pub value: Option<u64>,
    pub address: Option<String>,
    pub witness: Vec<String>,
}

/// An output without a standard address.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct NonstandardOutput {
    pub address: Option<String>,
    #[serde(rename = "pkscript")]
    pub script: String,
    pub value: u64,
    pub spent: bool,
    pub spender: Option<Spender>,
}

/// The transaction and input that spent an output.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct Spender {
    pub txid: String,
    pub input: u32,
}

/// An address of another portfolio. It is also in the other input or output map.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct OtherPortfolio {
    pub wallet: u64,
    pub portfolio: u64,
    pub path: String,
    #[serde(rename = "type")]
    pub account_type: String,
    pub label: String,
}

/// The address book entry for a counterparty.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct Contact {
    pub address: String,
    pub label: String,
    pub tags: Vec<Tag>,
    pub created: String,
}

/// An output that recovery with the current address gap would miss.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct PastGap {
    pub path: String,
    #[serde(rename = "type")]
    pub account_type: String,
    /// The path of the last used address before this output, if there is one.
    pub after: Option<String>,
    pub gap: u64,
}

/// A pending transaction that holds a coin this transaction spends.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct Rival {
    pub coin: OutPoint,
    #[serde(rename = "inwallet")]
    pub in_wallet: bool,
    /// The rival's ID as listed by pendingtxs.
    pub pending: String,
    /// Absent if the rival belongs to the portfolio of this view.
    pub portfolio: Option<PortfolioRef>,
    pub hold: CoinHold,
    pub sent: bool,
}

/// How a rival holds the coin.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
#[serde(rename_all = "lowercase")]
pub enum CoinHold {
    Spends,
    Replaces,
}
