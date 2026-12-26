//! The selected transaction and expandable identifiers.

use super::record::{description, direction, signed_amount, status, timestamp};
use super::{Row, label};
use crate::format::{self, Unit};
use adw::prelude::*;
use gtk::glib;
use hw_client::Transaction;
use std::rc::Rc;

pub(super) fn view(
    selection: &gtk::SingleSelection,
    rows: Rc<[Transaction]>,
    unit: Unit,
    unit_name: &str,
    close: &gtk::Button,
) -> gtk::Box {
    let heading = label("Transaction details", "ledger-inspector-title");
    heading.set_hexpand(true);
    let header = gtk::Box::new(gtk::Orientation::Horizontal, 8);
    header.add_css_class("ledger-inspector-header");
    header.append(&heading);
    header.append(close);

    let scroll = gtk::ScrolledWindow::builder().vexpand(true).build();
    let unit_name = unit_name.to_owned();
    let refresh = move |selection: &gtk::SingleSelection, scroll: &gtk::ScrolledWindow| {
        let content = match selection
            .selected_item()
            .and_downcast::<glib::BoxedAnyObject>()
        {
            Some(row) => {
                let tx = &rows[row.borrow::<Row>().index];
                transaction_details(tx, unit, &unit_name)
            }
            None => {
                let box_ = gtk::Box::new(gtk::Orientation::Vertical, 0);
                box_.add_css_class("ledger-inspector-hero");
                box_.append(&label(
                    "Select a transaction to see its details.",
                    "ledger-muted",
                ));
                box_
            }
        };
        scroll.set_child(Some(&content));
        scroll.vadjustment().set_value(0.0);
    };
    refresh(selection, &scroll);
    let weak_scroll = scroll.downgrade();
    selection.connect_selected_item_notify(move |selection| {
        if let Some(scroll) = weak_scroll.upgrade() {
            refresh(selection, &scroll);
        }
    });

    let inspector = gtk::Box::new(gtk::Orientation::Vertical, 0);
    inspector.add_css_class("ledger-inspector");
    inspector.append(&header);
    inspector.append(&scroll);
    inspector
}

fn transaction_details(tx: &Transaction, unit: Unit, unit_name: &str) -> gtk::Box {
    let status = status(tx);
    let card = gtk::Box::new(gtk::Orientation::Vertical, 8);
    card.add_css_class("ledger-inspector-hero");
    card.append(&wrapped_label(
        description(tx),
        "ledger-inspector-description",
    ));
    let amount = format!("{} {unit_name}", signed_amount(tx.amount, unit, true));
    let amount = wrapped_label(&amount, "ledger-inspector-amount");
    if tx.amount > 0 {
        amount.add_css_class("ledger-incoming");
    }
    card.append(&amount);
    let chip = label(status.title, "ledger-status");
    chip.add_css_class(status.class);
    chip.set_halign(gtk::Align::Start);
    card.append(&chip);

    let balance = tx.balance.map_or_else(
        || "Unavailable".to_owned(),
        |sat| format!("{} {unit_name}", signed_amount(sat, unit, false)),
    );
    let fee = format!("{} {unit_name}", format::amount(tx.fee, unit));
    let date = timestamp(tx).map(|time| time.trim_end_matches('Z').replace('T', " "));
    let date_title = if tx.pending.is_some() {
        "Created (UTC)"
    } else {
        "Date (UTC)"
    };
    let mut fields = vec![
        ("Direction", direction(tx)),
        (date_title, date.as_deref().unwrap_or("Unavailable")),
        ("Status", status.detail.as_str()),
        ("Running balance", balance.as_str()),
        ("Transaction fee", fee.as_str()),
    ];
    let tags = tx
        .tags
        .iter()
        .map(|tag| tag.name.as_str())
        .collect::<Vec<_>>()
        .join(", ");
    if !tags.is_empty() {
        fields.push(("Tags", &tags));
    }
    let data = detail_fields(&fields);
    data.add_css_class("ledger-inspector-record");

    let result = gtk::Box::new(gtk::Orientation::Vertical, 0);
    result.append(&card);
    result.append(&data);
    result.append(&technical_details(tx));
    result
}

fn detail_fields(fields: &[(&str, &str)]) -> gtk::Grid {
    let grid = gtk::Grid::builder()
        .row_spacing(10)
        .column_spacing(14)
        .build();
    for (row, &(name, value)) in fields.iter().enumerate() {
        let key = label(name, "ledger-muted");
        key.set_valign(gtk::Align::Start);
        let value = wrapped_label(value, "ledger-inspector-value");
        value.set_hexpand(true);
        value.set_selectable(true);
        grid.attach(&key, 0, row as i32, 1, 1);
        grid.attach(&value, 1, row as i32, 1, 1);
    }
    grid
}

fn technical_details(tx: &Transaction) -> gtk::Expander {
    let body = gtk::Box::new(gtk::Orientation::Vertical, 10);
    body.add_css_class("ledger-technical-body");
    if let Some(hash) = &tx.txid {
        body.append(&identifier("Transaction ID", hash));
    }
    if let Some(pending) = &tx.pending {
        body.append(&identifier("Unsigned transaction hash", &pending.nosighash));
    }

    let size = format!("{} vB", tx.size);
    let size_title = if tx.pending.as_ref().is_some_and(|pending| !pending.signed) {
        "Estimated size"
    } else {
        "Size"
    };
    body.append(&detail_fields(&[(size_title, &size)]));
    let expander = gtk::Expander::new(Some("Technical details"));
    expander.add_css_class("ledger-technical");
    expander.set_child(Some(&body));
    expander
}

fn identifier(name: &str, hash: &str) -> gtk::Box {
    let item = gtk::Box::new(gtk::Orientation::Vertical, 4);
    item.append(&label(name, "ledger-muted"));
    let hash = wrapped_label(hash, "ledger-identifier");
    hash.set_selectable(true);
    item.append(&hash);
    item
}

fn wrapped_label(text: &str, class: &str) -> gtk::Label {
    let label = label(text, class);
    label.set_wrap(true);
    label.set_wrap_mode(gtk::pango::WrapMode::WordChar);
    label
}
