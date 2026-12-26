//! Explain the state assigned by hw without guessing which address tag
//! imposed a lock. A pending holder is identified by its complete hash.

use super::super::{Unit, coins};
use super::{Amounts, Row, field, identifier, label, panel, section, tags, wrapped};
use adw::prelude::*;
use gtk::{Orientation::Vertical, glib};
use hw_client::{BlockRef, Coin, CoinLock};
use std::sync::Arc;

pub(in crate::screens::ledger) fn view(
    selection: &gtk::SingleSelection,
    rows: Arc<[Coin]>,
    unit: Unit,
    currency: &str,
    close: &gtk::Button,
) -> gtk::Box {
    let (panel, scroll) = panel("Coin details", close, None);
    let currency = currency.to_owned();
    let update = move |selection: &gtk::SingleSelection| {
        let content = match selection
            .selected_item()
            .and_downcast::<glib::BoxedAnyObject>()
        {
            Some(row) => details(
                &rows[row.borrow::<Row>().index],
                Amounts {
                    unit,
                    name: &currency,
                },
            ),
            None => section("Select a coin to see its details."),
        };
        scroll.set_child(Some(&content));
        scroll.vadjustment().set_value(0.);
        scroll.hadjustment().set_value(0.);
    };
    update(selection);
    selection.connect_selected_item_notify(update);
    panel
}

fn details(coin: &Coin, amounts: Amounts<'_>) -> gtk::Box {
    let body = gtk::Box::new(Vertical, 0);
    let hero = section("");
    hero.add_css_class("ledger-inspector-hero");
    let title = if !coin.address_label.is_empty() {
        &coin.address_label
    } else if coin.change {
        "Change"
    } else {
        "Receiving address"
    };
    hero.append(&wrapped(title, "ledger-inspector-description"));
    let amount = wrapped(&amounts.show(coin.value), "ledger-inspector-amount");
    amount.set_selectable(true);
    hero.append(&amount);
    let (name, class) = coins::status(coin);
    let status = label(name, "ledger-status");
    status.add_css_class(class);
    status.set_halign(gtk::Align::Start);
    hero.append(&status);
    if let Some(reason) = reason(coin) {
        hero.append(&wrapped(&reason, "inspector-note"));
    }
    body.append(&hero);
    if let Some(hash) = &coin.locked_by {
        let holder = section("");
        holder.append(&identifier("Held by", hash));
        let button = gtk::Button::builder()
            .label("View pending payment")
            .action_name("win.pending")
            .action_target(&hash.to_variant())
            .css_classes(["transactions"])
            .build();
        holder.append(&button);
        body.append(&holder);
    }
    let address = section("");
    address.append(&identifier("Address", &coin.address));
    address.append(&field(
        "Type",
        if coin.change { "Change" } else { "Receiving" },
    ));
    address.append(&field("Path", &coins::path(coin)));
    if !coin.address_tags.is_empty() {
        address.append(&tags(&coin.address_tags));
    }
    body.append(&address);
    let origin = section("");
    if !coin.tx_label.is_empty() {
        origin.append(&field("Transaction", &coin.tx_label));
    }
    origin.append(&identifier(
        "Coin",
        &format!("{}:{}", coin.outpoint.txid, coin.outpoint.index),
    ));
    origin.append(&field("Confirmations", &coin.confirmations.to_string()));
    if let BlockRef::Confirmed { height, .. } = coin.block {
        origin.append(&field("Block", &height.to_string()));
    }
    if let Some(time) = &coin.time {
        origin.append(&field(
            "Date (UTC)",
            &time.trim_end_matches('Z').replace('T', " "),
        ));
    }
    body.append(&origin);
    body
}

fn reason(coin: &Coin) -> Option<String> {
    Some(
        match coin.lock {
            Some(CoinLock::Transaction) => "A pending payment spends this coin.",
            Some(CoinLock::Replacement) => {
                "A pending payment replaces the transaction that created this coin."
            }
            Some(CoinLock::User) => "You locked this coin in hw.",
            Some(CoinLock::Tag) => "A tag on this address locks its coins.",
            Some(CoinLock::Tokens) => {
                "This coin holds Bitcoin Cash tokens. The wallet protects them from spending."
            }
            None if coin.immature => {
                return Some(format!(
                    "Mined coin · {} of 100 confirmations",
                    coin.confirmations
                ));
            }
            None if !coin.spendable => "Waiting for confirmation.",
            None => return None,
        }
        .into(),
    )
}
