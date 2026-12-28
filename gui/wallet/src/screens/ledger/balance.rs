//! Network holdings come from the portfolio, independent of the register filters.

use super::label;
use crate::format::{self, Unit};
use adw::prelude::*;
use gtk::Orientation::{Horizontal, Vertical};
use hw_client::Network;

pub(super) fn view(network: &Network, unit: Unit) -> gtk::Widget {
    // Let whole figures move to another line before cutting off any digits.
    let strip = adw::WrapBox::builder()
        .line_spacing(10)
        .css_classes(["ledger-figures"])
        .build();
    if !network.synced {
        strip.append(&label("Not synced", "ledger-muted"));
        return strip.upcast();
    }

    let balance = &network.balance;
    let currency = format::unit_name(&network.network, unit);
    for (name, value) in [
        ("Total", Some(balance.total)),
        ("Spendable", Some(balance.spendable)),
        ("Unspendable", balance.total.checked_sub(balance.spendable)),
    ] {
        let cell = match value {
            Some(amount) => figure(name, &format::amount(amount, unit), Some(currency)),
            None => figure(name, "—", None),
        };
        cell.set_hexpand(true);
        strip.append(&cell);
    }
    strip.append(&figure("Coins", &balance.coins.to_string(), None));
    strip.upcast()
}

fn figure(name: &str, text: &str, unit: Option<&str>) -> gtk::Box {
    let cell = gtk::Box::new(Vertical, 3);
    cell.add_css_class("holding");
    cell.append(&label(name, "caption"));

    let row = gtk::Box::new(Horizontal, 5);
    let value = label(text, "figure");
    value.set_selectable(true);
    value.set_valign(gtk::Align::Baseline);
    row.append(&value);
    if let Some(unit) = unit {
        let suffix = label(unit, "ledger-muted");
        suffix.set_valign(gtk::Align::Baseline);
        row.append(&suffix);
    }
    cell.append(&row);
    cell
}

#[cfg(test)]
mod tests {
    use super::{Unit, view};
    use crate::test_support::{labels, network};

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn holdings_split_the_network_total_and_count_coins_separately() {
        let strip = view(&network(), Unit::Sat);
        // 9,000 total − 7,000 spendable = 2,000 unspendable.
        assert_eq!(
            labels(&strip),
            [
                "Total",
                "9 000",
                "sat",
                "Spendable",
                "7 000",
                "sat",
                "Unspendable",
                "2 000",
                "sat",
                "Coins",
                "2",
            ]
        );
    }

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn a_network_that_never_synced_has_no_known_figures() {
        let mut network = network();
        network.synced = false;
        network.last_sync = None;
        assert_eq!(labels(&view(&network, Unit::Coin)), ["Not synced"]);
    }

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn spendable_above_total_leaves_the_remainder_unknown() {
        let mut network = network();
        network.balance.spendable = 10_000;
        let text = labels(&view(&network, Unit::Sat));
        assert!(text.windows(2).any(|pair| pair == ["Unspendable", "—"]));
    }
}
