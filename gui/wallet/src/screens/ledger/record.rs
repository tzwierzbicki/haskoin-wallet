//! Plain text shared by the register and the inspector.

use crate::format::{self, Unit};
use hw_client::Transaction;

pub(super) struct Status {
    pub(super) title: &'static str,
    pub(super) class: &'static str,
    pub(super) detail: String,
}

pub(super) fn status(tx: &Transaction) -> Status {
    let (title, class, detail) = if tx.dead && !tx.replaced_by.is_empty() {
        (
            "Replaced",
            "ledger-dead",
            "Another transaction took its place".to_owned(),
        )
    } else if tx.dead {
        ("Dead", "ledger-dead", "No longer on the network".to_owned())
    } else if let Some(pending) = &tx.pending {
        if pending.conflicted {
            (
                "Conflicted",
                "ledger-dead",
                "An input is spent or unavailable".to_owned(),
            )
        } else if pending.online {
            (
                "Online",
                "ledger-waiting",
                "May already be on the network".to_owned(),
            )
        } else if pending.signed {
            (
                "Not sent",
                "ledger-waiting",
                "Signed and waiting to be sent".to_owned(),
            )
        } else {
            (
                "Not signed",
                "ledger-waiting",
                "Waiting for a signature".to_owned(),
            )
        }
    } else if tx.confirmations > 0 {
        let noun = if tx.confirmations == 1 {
            "confirmation"
        } else {
            "confirmations"
        };
        (
            "Confirmed",
            "ledger-confirmed",
            format!("{} {noun}", tx.confirmations),
        )
    } else {
        (
            "Unconfirmed",
            "ledger-unconfirmed",
            "0 confirmations".to_owned(),
        )
    };
    Status {
        title,
        class,
        detail,
    }
}

pub(super) fn timestamp(tx: &Transaction) -> Option<&str> {
    tx.time
        .as_deref()
        .or_else(|| tx.pending.as_ref()?.created.as_deref())
}

pub(super) fn description(tx: &Transaction) -> &str {
    if tx.label.is_empty() {
        match tx.direction.as_str() {
            "incoming" => "Incoming transaction",
            "outgoing" => "Outgoing transaction",
            "internal" => "Internal transfer",
            "external" => "External transaction",
            _ => "Transaction",
        }
    } else {
        &tx.label
    }
}

pub(super) fn direction(tx: &Transaction) -> &str {
    match tx.direction.as_str() {
        "incoming" => "Incoming",
        "outgoing" => "Outgoing",
        "internal" => "Internal",
        "external" => "External",
        value => value,
    }
}

pub(super) fn signed_amount(value: i64, unit: Unit, show_gain: bool) -> String {
    let prefix = if value < 0 {
        "−"
    } else if show_gain && value > 0 {
        "+"
    } else {
        ""
    };
    format!("{prefix}{}", format::amount(value.unsigned_abs(), unit))
}
