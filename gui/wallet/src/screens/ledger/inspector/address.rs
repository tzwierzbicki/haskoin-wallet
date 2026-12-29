//! Show the exact address supplied by hw in text, clipboard and QR form.

use super::super::addresses;
use super::{Amounts, Details, field, identifier, label, section, tags, wrapped};
use adw::prelude::*;
use gtk::Orientation::Vertical;
use hw_client::Address;

pub(in crate::screens::ledger) fn details(a: &Address, amounts: Amounts<'_>) -> Details {
    let body = gtk::Box::new(Vertical, 0);
    let hero = section("");
    hero.add_css_class("ledger-inspector-hero");
    let kind = if a.internal {
        "Change address"
    } else {
        "Receiving address"
    };
    if !a.label.is_empty() {
        hero.append(&wrapped(&a.label, "ledger-inspector-description"));
    }
    hero.append(&identifier(kind, &a.address));
    let qr = crate::screens::qr::address(&a.address);
    qr.set_margin_top(0);
    hero.append(&qr);
    body.append(&hero);

    let info = section("");
    let (usage, class) = addresses::status(a);
    let badge = label(usage, "ledger-status");
    badge.add_css_class(class);
    badge.set_halign(gtk::Align::Start);
    info.append(&badge);
    info.append(&field("Path", &addresses::path(a)));
    info.append(&field(
        "Created (UTC)",
        &a.created.trim_end_matches('Z').replace('T', " "),
    ));
    if !a.tags.is_empty() {
        info.append(&tags(&a.tags));
    }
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
    Details::label_and_tags(body, !a.internal, !a.tags.is_empty())
}
