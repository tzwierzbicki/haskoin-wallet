//! Plain text shared by the overview, register and inspector.

use crate::format::{self, Unit};
use hw_client::Transaction;

pub struct Status {
    pub title: &'static str,
    pub class: &'static str,
    pub detail: String,
}

pub fn status(tx: &Transaction) -> Status {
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

pub fn timestamp(tx: &Transaction) -> Option<&str> {
    tx.time
        .as_deref()
        .or_else(|| tx.pending.as_ref()?.created.as_deref())
}

/// The display name is shared with search. The pencil edits only the saved label.
pub fn description(tx: &Transaction) -> &str {
    if !tx.label.is_empty() {
        return &tx.label;
    }
    if let Some(name) = destination_label(tx).filter(|name| !name.is_empty()) {
        return name;
    }
    match tx.direction.as_str() {
        "incoming" => "Incoming transaction",
        "outgoing" => "Outgoing transaction",
        "internal" => "Internal transfer",
        "external" => "External transaction",
        _ => "Transaction",
    }
}

// A receipt concerns only our outputs. For a payment, exclude only known
// change so that one contact never stands in for several recipients.
fn destination_label(tx: &Transaction) -> Option<&str> {
    match tx.direction.as_str() {
        "incoming" if tx.own_outputs.len() == 1 => Some(&tx.own_outputs.values().next()?.label),
        "outgoing"
            if tx.other_outputs.len() == 1
                && tx.nonstandard_outputs.is_empty()
                && tx.own_outputs.values().all(|o| o.change == Some(true)) =>
        {
            let address = tx.other_outputs.keys().next()?;
            Some(&tx.contacts.get(address)?.label)
        }
        _ => None,
    }
}

pub fn direction(tx: &Transaction) -> &str {
    match tx.direction.as_str() {
        "incoming" => "Incoming",
        "outgoing" => "Outgoing",
        "internal" => "Internal",
        "external" => "External",
        value => value,
    }
}

pub fn signed_amount(value: i64, unit: Unit, show_gain: bool) -> String {
    let prefix = if value < 0 {
        "−"
    } else if show_gain && value > 0 {
        "+"
    } else {
        ""
    };
    format!("{prefix}{}", format::amount(value.unsigned_abs(), unit))
}

#[cfg(test)]
mod tests {
    use super::description;
    use crate::test_support::support::ledger_rows;

    // A saved label should take precedence over a known recipient.
    #[test]
    fn a_transaction_label_takes_priority_over_the_contact() {
        let mut tx = ledger_rows().remove(0);
        tx.own_outputs.values_mut().next().unwrap().change = Some(true);
        assert_eq!(description(&tx), "Draft replacement");
    }

    // Returning change to the wallet should still leave one named recipient.
    #[test]
    fn a_payment_to_one_contact_uses_their_name_even_with_change() {
        let mut tx = ledger_rows().remove(0);
        tx.label.clear();
        tx.own_outputs.values_mut().next().unwrap().change = Some(true);
        assert_eq!(description(&tx), "Repair Workshop");
    }

    // An output of unknown purpose could be another payment to the wallet.
    #[test]
    fn an_unidentified_wallet_output_is_not_assumed_to_be_change() {
        let mut tx = ledger_rows().remove(0);
        tx.label.clear();
        assert_eq!(description(&tx), "Outgoing transaction");
    }

    // A single known contact should not speak for a whole batch of recipients.
    #[test]
    fn a_payment_to_two_recipients_keeps_a_generic_description() {
        let mut tx = ledger_rows().remove(0);
        tx.label.clear();
        tx.own_outputs.clear();
        tx.other_outputs
            .insert("17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo".into(), 9000);
        assert_eq!(description(&tx), "Outgoing transaction");
    }

    // An address label should not describe a receipt split across wallet addresses.
    #[test]
    fn a_receipt_at_two_addresses_keeps_a_generic_description() {
        let mut rows = ledger_rows();
        let mut receipt = rows.remove(3);
        receipt.label.clear();
        receipt.own_outputs.append(&mut rows[0].own_outputs);
        assert_eq!(description(&receipt), "Incoming transaction");
    }
}
