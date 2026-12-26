//! Shared display order for Summary and the address lists. Only hw knows
//! which output is change. An older response can still identify ownership.

use hw_client::{OtherPortfolio, OwnInput, OwnOutput, Transaction};
use std::cmp::Reverse;

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(super) enum Group {
    Received,
    Recipients,
    Destination,
    Own,
    Change,
    Other,
}

impl Group {
    pub(super) fn heading(self) -> &'static str {
        match self {
            Self::Received => "Received by this portfolio",
            Self::Recipients => "Recipients",
            Self::Destination => "Destination",
            Self::Own => "To this portfolio",
            Self::Change => "Change",
            Self::Other => "Other outputs",
        }
    }
}

pub(super) struct Output<'a> {
    pub address: &'a str,
    pub total: &'a u64,
    pub own: Option<&'a OwnOutput>,
    pub group: Group,
}

pub(super) fn outputs(tx: &Transaction) -> Vec<Output<'_>> {
    let own = tx.own_outputs.iter().map(|(address, output)| Output {
        address,
        total: &output.value,
        own: Some(output),
        group: match (tx.direction.as_str(), output.change) {
            ("incoming", _) => Group::Received,
            (_, Some(true)) => Group::Change,
            ("internal", Some(false)) => Group::Destination,
            ("outgoing", Some(false)) => Group::Recipients,
            _ => Group::Own,
        },
    });
    let other = tx.other_outputs.iter().map(|(address, total)| Output {
        address,
        total,
        own: None,
        group: match tx.direction.as_str() {
            "outgoing" | "external" => Group::Recipients,
            _ => Group::Other,
        },
    });
    let mut rows: Vec<_> = own.chain(other).collect();
    rows.sort_by_cached_key(|row| {
        let named = row.own.is_some_and(|o| !o.label.is_empty());
        (
            row.group,
            priority(tx, row.address, named),
            Reverse(*row.total),
        )
    });
    rows
}

// Keep the address maps' stable order for ties.
fn priority(tx: &Transaction, address: &str, labelled: bool) -> u8 {
    if tx.contacts.contains_key(address) {
        0
    } else if labelled
        || tx
            .other_portfolios
            .get(address)
            .is_some_and(|p| !p.label.is_empty())
    {
        1
    } else if tx.other_portfolios.contains_key(address) {
        2
    } else {
        3
    }
}

pub(super) fn own_inputs(tx: &Transaction) -> Vec<(&String, &OwnInput)> {
    let mut inputs: Vec<_> = tx.own_inputs.iter().collect();
    inputs.sort_by_key(|(_, input)| (input.label.is_empty(), Reverse(input.value)));
    inputs
}

pub(super) fn other_inputs(tx: &Transaction) -> Vec<(&String, &u64)> {
    let mut inputs: Vec<_> = tx.other_inputs.iter().collect();
    inputs.sort_by_cached_key(|(address, value)| {
        (
            !tx.other_portfolios.contains_key(*address),
            priority(tx, address, false),
            Reverse(**value),
        )
    });
    inputs
}

pub(super) fn portfolio_name(p: &OtherPortfolio) -> String {
    format!("wallet{} · portfolio{}", p.wallet, p.portfolio)
}

/// Only name a funding portfolio when it accounts for every input.
/// A contact at one input does not establish who sent the payment.
pub(super) fn funding_portfolio(tx: &Transaction) -> Option<String> {
    if !tx.own_inputs.is_empty() || !tx.nonstandard_inputs.is_empty() {
        return None;
    }
    let mut inputs = tx.other_inputs.keys();
    let first = tx.other_portfolios.get(inputs.next()?)?;
    inputs
        .all(|address| {
            tx.other_portfolios
                .get(address)
                .is_some_and(|p| p.wallet == first.wallet && p.portfolio == first.portfolio)
        })
        .then(|| portfolio_name(first))
}

#[cfg(test)]
mod tests;
