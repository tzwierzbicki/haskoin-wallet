//! Compare networks in aligned columns, with breakdowns and the last sync
//! below a disclosure. The same widgets stack on narrow screens.

use std::collections::{BTreeMap, BTreeSet};

use adw::prelude::*;
use gtk::Orientation::{Horizontal, Vertical};
use hw_client::{CoinBalance, LastSync, Network};

use super::{coins, icon, open};
use crate::{
    format::{Unit, amount, network_name, unit_name},
    screens::{copy_button, flexible, label, wrapped},
};

const TITLES: [&str; 3] = ["Total", "Spendable", "Unspendable"];

pub(super) fn view(
    networks: &[Network],
    offline: &BTreeSet<String>,
    balances: &BTreeMap<String, CoinBalance>,
    unit: Unit,
    fold: &adw::Breakpoint,
) -> gtk::Box {
    let table = gtk::Box::new(Vertical, 0);
    let sizes: [gtk::SizeGroup; 5] =
        std::array::from_fn(|_| gtk::SizeGroup::new(gtk::SizeGroupMode::Horizontal));
    let header = gtk::Box::new(Horizontal, 14);
    header.add_css_class("balance-head");
    for (i, title) in ["Network", TITLES[0], TITLES[1], TITLES[2], ""]
        .into_iter()
        .enumerate()
    {
        let title = label(title, "subtle");
        title.set_xalign(if i == 0 { 0.0 } else { 1.0 });
        title.set_hexpand(i == 0);
        sizes[i].add_widget(&title);
        header.append(&title);
    }
    table.append(&header);
    fold.add_setter(&header, "visible", Some(&false.to_value()));
    for n in networks {
        let saved = balances.get(&n.network);
        let offline = offline.contains(&n.network);
        let detail = n.synced.then(|| details(n, saved, unit));
        let row = gtk::Box::new(Horizontal, 14);
        row.add_css_class("balance-summary");
        let name = network(n, offline, unit, detail.as_ref());
        name.set_hexpand(true);
        sizes[0].add_widget(&name);
        row.append(&name);
        row.append(&figures(n, saved, unit, &sizes, fold));
        let actions = actions(n);
        sizes[4].add_widget(&actions);
        row.append(&actions);
        stack(&row, fold);
        table.append(&row);
        if let Some(detail) = detail {
            table.append(&detail);
        } else {
            let hint = wrapped(
                if offline {
                    "This network is offline. Configure a server in hw before syncing. Existing addresses are available."
                } else {
                    "Select Sync to read the balance and transactions from the server."
                },
                "subtle",
            );
            hint.add_css_class("balance-hint");
            table.append(&hint);
        }
    }
    table
}

fn stack(row: &gtk::Box, fold: &adw::Breakpoint) {
    fold.add_setter(row, "orientation", Some(&Vertical.to_value()));
    fold.add_setter(row, "spacing", Some(&6i32.to_value()));
}

fn figures(
    n: &Network,
    saved: Option<&CoinBalance>,
    unit: Unit,
    sizes: &[gtk::SizeGroup; 5],
    fold: &adw::Breakpoint,
) -> gtk::Box {
    let figures = gtk::Box::new(Horizontal, 14);
    figures.add_css_class("balance-figures");
    figures.set_hexpand(false);
    stack(&figures, fold);
    if !n.synced {
        fold.add_setter(&figures, "visible", Some(&false.to_value()));
    }
    // hw can omit a synced network with no coins from the balances listing.
    let values = [
        n.balance.total,
        n.balance.spendable,
        saved.map_or(0, |b| b.unspendable),
    ];
    for (i, value) in values.into_iter().enumerate() {
        let pair = gtk::Box::new(Horizontal, 8);
        pair.add_css_class("balance-figure");
        let caption = label(TITLES[i], "subtle");
        caption.set_visible(false);
        fold.add_setter(&caption, "visible", Some(&true.to_value()));
        pair.append(&caption);
        let cell = if !n.synced {
            label("—", "subtle").upcast::<gtk::Widget>()
        } else if i == 2 && value > 0 {
            let link = coins(&n.network, "unspendable");
            link.set_tooltip_text(Some("Show unspendable coins"));
            link.set_css_classes(&["flat", "balance-value-link"]);
            link.set_child(Some(&number(value, &n.network, unit, "balance-amount")));
            link.upcast()
        } else {
            let style = if i == 0 {
                "balance-total"
            } else {
                "balance-amount"
            };
            number(value, &n.network, unit, style).upcast()
        };
        cell.set_hexpand(true);
        cell.set_halign(gtk::Align::End);
        pair.append(&cell);
        sizes[i + 1].add_widget(&pair);
        figures.append(&pair);
    }
    figures
}

fn network(n: &Network, offline: bool, unit: Unit, detail: Option<&adw::WrapBox>) -> gtk::Box {
    let row = gtk::Box::new(Horizontal, 10);
    if let Some(detail) = detail {
        let hint = format!("Balance details · {}", network_name(&n.network));
        let toggle = gtk::ToggleButton::builder()
            .icon_name("pan-end-symbolic")
            .css_classes(["flat", "balance-more"])
            .tooltip_text(&hint)
            .valign(gtk::Align::Start)
            .build();
        toggle.update_property(&[gtk::accessible::Property::Label(&hint)]);
        toggle.update_state(&[gtk::accessible::State::Expanded(Some(false))]);
        toggle
            .bind_property("active", detail, "visible")
            .sync_create()
            .build();
        toggle.connect_toggled(move |toggle| {
            toggle.update_state(&[gtk::accessible::State::Expanded(Some(toggle.is_active()))]);
            toggle.set_icon_name(if toggle.is_active() {
                "pan-down-symbolic"
            } else {
                "pan-end-symbolic"
            });
        });
        row.append(&toggle);
    } else {
        let space = gtk::Box::new(Horizontal, 0);
        space.set_width_request(28);
        row.append(&space);
    }
    let image = icon(&n.network, 21);
    image.set_valign(gtk::Align::Start);
    row.append(&image);
    let text = gtk::Box::new(Vertical, 3);
    text.append(&wrapped(network_name(&n.network), "heading"));
    if offline {
        text.append(&label("Offline", "subtle"));
    }
    if !n.synced {
        text.append(&label("Not synced", "subtle"));
    }
    if n.synced && n.balance.unconfirmed > 0 {
        text.append(&wrapped(
            &format!(
                "Unconfirmed · {} {}",
                amount(n.balance.unconfirmed, unit),
                unit_name(&n.network, unit)
            ),
            "subtle",
        ));
    }
    row.append(&text);
    row
}

fn number(value: u64, network: &str, unit: Unit, style: &str) -> gtk::Box {
    let pair = gtk::Box::new(Horizontal, 6);
    let value = label(&amount(value, unit), style);
    pair.append(&value);
    let currency = label(unit_name(network, unit), "subtle");
    currency.add_css_class("balance-currency");
    pair.append(&currency);
    pair
}

fn actions(n: &Network) -> gtk::Box {
    let row = gtk::Box::new(Horizontal, 12);
    row.add_css_class("balance-actions");
    row.set_halign(gtk::Align::End);
    if n.synced {
        let txs = open(&n.network, "win.network");
        txs.set_label("Transactions");
        row.append(&txs);
        let all = coins(&n.network, "all");
        all.set_label(&format!("Coins  {}", n.balance.coins));
        row.append(&all);
    }
    let addresses = open(&n.network, "win.addresses");
    addresses.set_label(&format!("Addresses  {}", n.addresses));
    row.append(&addresses);
    row
}

fn details(n: &Network, balance: Option<&CoinBalance>, unit: Unit) -> adw::WrapBox {
    let row = adw::WrapBox::builder()
        .child_spacing(40)
        .line_spacing(16)
        .css_classes(["balance-details"])
        .build();
    let captions = gtk::SizeGroup::new(gtk::SizeGroupMode::Horizontal);
    let confirmation = group("Confirmation");
    for (name, value) in [
        ("Confirmed", n.balance.confirmed),
        ("Unconfirmed", n.balance.unconfirmed),
    ] {
        confirmation.append(&detail_line(&captions, name, value, n, unit, None));
    }
    row.append(&confirmation);
    if let Some(b) = balance.filter(|b| b.unspendable > 0) {
        let locks = group("Unspendable coins");
        for (name, value, reason) in [
            ("Pending payments", b.locked_by_tx, "pending"),
            ("Locked by you", b.locked_by_user, "user"),
            ("Locked by tag", b.locked_by_tag, "tag"),
            ("Locked by tokens", b.locked_by_tokens, "tokens"),
            ("Not spendable yet", b.not_spendable_yet, "waiting"),
        ] {
            if value > 0 {
                locks.append(&detail_line(&captions, name, value, n, unit, Some(reason)));
            }
        }
        row.append(&locks);
    }
    if let Some(sync) = &n.last_sync {
        row.append(&last_sync(&captions, sync));
    }
    row
}

fn group(title: &str) -> gtk::Box {
    let column = gtk::Box::new(Vertical, 4);
    column.set_hexpand(false);
    column.set_halign(gtk::Align::Start);
    column.append(&label(title, "heading"));
    column
}

// Share the first column even when a section wraps onto the next line.
fn detail_row(captions: &gtk::SizeGroup, name: &str, value: &impl IsA<gtk::Widget>) -> gtk::Box {
    let row = gtk::Box::new(Horizontal, 16);
    row.add_css_class("balance-detail-row");
    let caption = label(name, "subtle");
    captions.add_widget(&caption);
    row.append(&caption);
    row.append(value);
    row
}

fn last_sync(captions: &gtk::SizeGroup, sync: &LastSync) -> gtk::Box {
    let saved = group("Last sync");
    for (name, time) in [("Completed", &sync.time), ("Block time", &sync.block_time)] {
        let utc = time.trim_end_matches('Z').replace('T', " ");
        let value = label(&format!("{utc} UTC"), "sync-time");
        saved.append(&detail_row(captions, name, &value));
    }
    let block = gtk::Box::new(Horizontal, 8);
    let hash = flexible(&sync.block, "monospace");
    hash.set_ellipsize(gtk::pango::EllipsizeMode::Middle);
    hash.set_max_width_chars(16);
    hash.set_hexpand(false);
    block.append(&hash);
    block.append(&copy_button("block hash", &sync.block));
    saved.append(&detail_row(
        captions,
        &format!("Block {}", sync.height),
        &block,
    ));
    saved
}

fn detail_line(
    captions: &gtk::SizeGroup,
    name: &str,
    value: u64,
    n: &Network,
    unit: Unit,
    reason: Option<&str>,
) -> gtk::Widget {
    let amount = number(value, &n.network, unit, "balance-detail-amount");
    amount.set_hexpand(true);
    amount.set_halign(gtk::Align::End);
    let row = detail_row(captions, name, &amount);
    if let Some(reason) = reason {
        let link = coins(&n.network, reason);
        link.set_css_classes(&["flat", "balance-detail-link"]);
        link.set_child(Some(&row));
        link.upcast()
    } else {
        row.upcast()
    }
}

#[cfg(test)]
mod tests;
