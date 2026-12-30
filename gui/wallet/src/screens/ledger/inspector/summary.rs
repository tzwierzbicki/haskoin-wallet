//! Wallet status and amounts, followed by the exact transaction identifiers.

use super::{
    Amounts, Details, field, identifier, label, purpose, record, section, tag_section, tags,
    wrapped,
};
use crate::screens::edit::Inline;
use adw::prelude::*;
use gtk::Orientation::{Horizontal, Vertical};
use hw_client::{BlockRef, CoinHold, Record, Transaction};
use std::rc::Rc;

pub(super) fn view(
    tx: &Transaction,
    amounts: Amounts<'_>,
    tabs: &adw::ToggleGroup,
    edits: &Rc<Inline>,
) -> Details {
    let body = gtk::Box::new(Vertical, 0);
    append_headline(&body, tx, amounts, edits);
    notices(&body, tx);
    if let Some(purpose) = purpose::view(tx, amounts, tabs) {
        body.append(&purpose);
    }
    body.append(&accounting(tx, amounts));
    let ids = section("");
    if let Some(id) = &tx.txid {
        ids.append(&identifier("Transaction ID", id));
    }
    if let Some(pending) = &tx.pending {
        ids.append(&identifier("Unsigned transaction hash", &pending.nosighash));
    }
    body.append(&ids);
    body.append(&technical(tx, amounts));
    Details::without_footer(body)
}

fn append_headline(body: &gtk::Box, tx: &Transaction, amounts: Amounts<'_>, edits: &Rc<Inline>) {
    let hero = section("");
    hero.add_css_class("ledger-inspector-hero");
    let title = wrapped(record::description(tx), "ledger-inspector-description");
    title.set_selectable(true);
    let id = tx
        .pending
        .as_ref()
        .map(|pending| &pending.nosighash)
        .or(tx.txid.as_ref());
    let tag_row = if let Some(id) = id {
        let (heading, chips) = edits.fields(
            Record::Transaction {
                network: edits.network.clone(),
                id: id.clone(),
            },
            &title,
            Some(&tx.label),
            &tx.tags,
        );
        hero.append(&heading);
        Some(tag_section(&chips))
    } else {
        hero.append(&title);
        (!tx.tags.is_empty()).then(|| tag_section(&tags(&tx.tags, None)))
    };
    let figure = record::signed_amount(tx.amount, amounts.unit, true);
    let amount = wrapped(
        &format!("{figure} {}", amounts.name),
        "ledger-inspector-amount",
    );
    amount.set_selectable(true);
    if tx.amount > 0 && !tx.dead {
        amount.add_css_class("ledger-incoming");
    }
    hero.append(&amount);
    let status = record::status(tx);
    let line = gtk::Box::new(Horizontal, 8);
    let chip = label(status.title, "ledger-status");
    chip.add_css_class(status.class);
    chip.set_valign(gtk::Align::Center);
    line.append(&chip);
    if tx.confirmations > 0 || tx.dead || tx.pending.is_some() {
        line.append(&wrapped(&status.detail, "inspector-note"));
    }
    hero.append(&line);
    body.append(&hero);
    let row = tag_row.unwrap_or_else(super::empty_tag_section);
    super::source::transaction(&row, tx, edits);
    if row.first_child().is_some() {
        body.append(&row);
    }
}

fn spends(tx: &Transaction) -> bool {
    matches!(tx.direction.as_str(), "outgoing" | "internal")
}

fn accounting(tx: &Transaction, amounts: Amounts<'_>) -> gtk::Box {
    let data = section("");
    let date = record::timestamp(tx).map(|time| time.trim_end_matches('Z').replace('T', " "));
    let date_title = if tx.pending.is_some() {
        "Created (UTC)"
    } else {
        "Date (UTC)"
    };
    if spends(tx) {
        data.append(&field("Transaction fee", &amounts.show(tx.fee)));
    }
    let balance = tx.balance.map(|value| {
        format!(
            "{} {}",
            record::signed_amount(value, amounts.unit, false),
            amounts.name
        )
    });
    data.append(&field("Running balance", balance.as_deref().unwrap_or("—")));
    data.append(&field("Direction", record::direction(tx)));
    data.append(&field(date_title, date.as_deref().unwrap_or("Unavailable")));
    if let Some(BlockRef::Confirmed { height, .. }) = tx.block {
        data.append(&field("Block", &height.to_string()));
    }
    data
}

fn notices(body: &gtk::Box, tx: &Transaction) {
    for id in &tx.replaced_by {
        body.append(&section_with_id("Replaced by", id));
    }
    if let Some(pending) = &tx.pending {
        for id in &pending.replaces {
            body.append(&section_with_id("Proposed replacement for", id));
        }
    }
    for gap in &tx.past_gap {
        let notice = section("Beyond the recovery gap");
        notice.append(&wrapped(
            &format!(
                "{} {} is beyond the current gap of {} addresses.",
                gap.account_type, gap.path, gap.gap
            ),
            "inspector-note",
        ));
        body.append(&notice);
    }
    for rival in &tx.rivals {
        let notice = section("Conflicting payment");
        let text = match rival.hold {
            CoinHold::Spends => "Another pending payment spends this coin.",
            CoinHold::Replaces => {
                "Another pending payment replaces the transaction that created this coin."
            }
        };
        notice.append(&wrapped(text, "inspector-note"));
        notice.append(&identifier(
            "Coin",
            &format!("{}:{}", rival.coin.txid, rival.coin.index),
        ));
        let name = if rival.sent {
            "Sent payment"
        } else {
            "Pending payment"
        };
        notice.append(&identifier(name, &rival.pending));
        if let Some(p) = rival.portfolio {
            notice.append(&field(
                "Portfolio",
                &format!("wallet{} · portfolio{}", p.wallet, p.portfolio),
            ));
        }
        body.append(&notice);
    }
}

fn section_with_id(name: &str, id: &str) -> gtk::Box {
    let row = section("");
    row.add_css_class("inspector-replacement");
    row.append(&identifier(name, id));
    row
}

fn technical(tx: &Transaction, amounts: Amounts<'_>) -> gtk::Expander {
    let fields = gtk::Box::new(Vertical, 8);
    fields.add_css_class("ledger-technical-body");
    if !spends(tx) {
        fields.append(&field("Transaction fee", &amounts.show(tx.fee)));
    }
    if let Some(rate) = tx.fee_rate {
        fields.append(&field("Fee rate", &format!("{rate} sat/vB")));
    }
    let unsigned = tx.pending.as_ref().is_some_and(|p| !p.signed);
    let size_title = if unsigned { "Estimated size" } else { "Size" };
    fields.append(&field(size_title, &format!("{} vB", tx.size)));
    if let Some(BlockRef::Confirmed { position, .. }) = tx.block {
        fields.append(&field("Block position", &position.to_string()));
    }
    if let Some(version) = tx.version {
        fields.append(&field("Version", &version.to_string()));
    }
    if let Some(lock) = tx.lock_time {
        let value = if lock == 0 {
            "None".to_owned()
        } else {
            lock.to_string()
        };
        fields.append(&field("Lock time", &value));
    }
    if !tx.account_types.is_empty() {
        fields.append(&field("Account types", &tx.account_types.join(", ")));
    }
    if let Some(change) = tx.change_in_fee {
        fields.append(&field("Change added to fee", &amounts.show(change)));
    }
    if !tx.sequences.is_empty() {
        let values = tx
            .sequences
            .iter()
            .map(u32::to_string)
            .collect::<Vec<_>>()
            .join(", ");
        fields.append(&field("Input sequences", &values));
    }
    let more = gtk::Expander::new(Some("Technical details"));
    more.add_css_class("ledger-technical");
    more.set_visible(fields.first_child().is_some());
    more.set_child(Some(&fields));
    more
}
