//! Show the exact address supplied by hw in text, clipboard and QR form.

use super::super::addresses;
use super::{Amounts, Details, copy_button, field, label, section, tag_section, wrapped};
use crate::screens::edit::Inline;
use adw::prelude::*;
use gtk::Orientation::{Horizontal, Vertical};
use hw_client::{Address, Record};
use std::rc::Rc;

pub(in crate::screens::ledger) fn details(
    a: &Address,
    amounts: Amounts<'_>,
    edits: &Rc<Inline>,
) -> Details {
    let body = gtk::Box::new(Vertical, 0);
    let hero = section("");
    hero.add_css_class("ledger-inspector-hero");
    hero.add_css_class("address-hero");
    hero.set_spacing(2);
    let kind = if a.internal {
        "Change address"
    } else {
        "Receiving address"
    };
    let title = if a.label.is_empty() {
        wrapped("Add label", "inspector-note")
    } else {
        wrapped(&a.label, "ledger-inspector-description")
    };
    let (heading, chips) = edits.fields(
        Record::Address {
            network: edits.network.clone(),
            address: a.address.clone(),
        },
        &title,
        (!a.internal).then_some(a.label.as_str()),
        &a.tags,
    );
    if !a.internal || !a.label.is_empty() {
        hero.append(&heading);
    }
    let identity = gtk::Box::new(Horizontal, 8);
    identity.append(&label(kind, "inspector-key"));
    let (usage, class) = addresses::status(a);
    let badge = label(usage, "ledger-status");
    badge.add_css_class(class);
    identity.append(&badge);
    hero.append(&identity);
    body.append(&hero);
    body.append(&tag_section(&chips));

    let payment = section("");
    payment.add_css_class("address-code");
    payment.set_spacing(1);
    let address = gtk::Box::new(Horizontal, 6);
    let text = wrapped(&a.address, "ledger-identifier");
    text.set_hexpand(true);
    text.set_selectable(true);
    address.append(&text);
    address.append(&copy_button(kind, &a.address));
    payment.append(&address);
    let qr = crate::screens::qr::address(&a.address);
    qr.set_margin_top(0);
    payment.append(&qr);
    body.append(&payment);

    let info = section("");
    info.append(&field("Path", &addresses::path(a)));
    info.append(&field(
        "Created (UTC)",
        &a.created.trim_end_matches('Z').replace('T', " "),
    ));
    body.append(&info);
    if let Some(b) = &a.balance {
        info.append(&field("Received", &amounts.show(b.received)));
        info.append(&field("Transactions", &b.txs.to_string()));
        let funds = section("Balance");
        funds.append(&wrapped(&amounts.show(b.total), "ledger-inspector-amount"));
        funds.append(&field("Spendable", &amounts.show(b.spendable)));
        funds.append(&field("Confirmed", &amounts.show(b.confirmed)));
        funds.append(&field("Unconfirmed", &amounts.show(b.unconfirmed)));
        funds.append(&field("Coins", &b.coins.to_string()));
        body.append(&funds);
    } else {
        info.append(&wrapped(
            "Sync this network in hw, then refresh to see usage and balances.",
            "inspector-note",
        ));
    }
    Details::without_footer(body)
}
