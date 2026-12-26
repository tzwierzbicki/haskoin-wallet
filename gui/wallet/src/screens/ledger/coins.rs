//! Unspent outputs in wallet order. A reason link from the overview opens
//! the same list with a filter, so clearing it always returns to all coins.

use super::{Row, Sheet, Tab, Toolbar, balance, filters, format, inspector, label, layout, table};
use crate::{format::Unit, state::coins::Filter};
use adw::prelude::*;
use gtk::{
    Orientation::{Horizontal, Vertical},
    glib,
};
use hw_client::{Coin, CoinLock, Network, OutPoint};
use std::sync::Arc;

pub struct Register {
    sheet: Sheet,
    reason: gtk::DropDown,
    rows: Arc<[Coin]>,
    network: String,
}

impl Register {
    fn selected(&self) -> Option<&OutPoint> {
        let row = self
            .sheet
            .selection
            .selected_item()?
            .downcast::<glib::BoxedAnyObject>()
            .ok()?;
        Some(&self.rows[row.borrow::<Row>().index].outpoint)
    }
}

pub fn view(
    holdings: &Network,
    unit: Unit,
    rows: Arc<[Coin]>,
    initial: Filter,
    previous: Option<Register>,
) -> (gtk::Widget, Register) {
    let previous = previous
        .as_ref()
        .filter(|old| old.network == holdings.network);
    let search = gtk::SearchEntry::builder()
        .placeholder_text("Search coins")
        .width_chars(17)
        .max_width_chars(17)
        .valign(gtk::Align::Center)
        .tooltip_text("Search by address, tag, label, path or identifier (Ctrl+F)")
        .build();
    let reason = gtk::DropDown::from_strings(&Filter::OPTIONS.map(|(_, _, name)| name));
    reason.update_property(&[gtk::accessible::Property::Label("Coin availability")]);
    if let Some(old) = previous {
        search.set_text(&old.sheet.search.text());
        reason.set_selected(old.reason.selected());
    } else {
        reason.set_selected(
            Filter::OPTIONS
                .iter()
                .position(|(filter, ..)| *filter == initial)
                .unwrap() as u32,
        );
    }
    let toolbar = Toolbar::new(&holdings.network, unit, Tab::Coins, &search);
    let (bar, model) = filter_bar(&search, &reason, &rows);
    let selection = gtk::SingleSelection::new(Some(model.clone()));
    if let Some(id) = previous.and_then(Register::selected)
        && let Some(index) =
            (0..model.n_items()).find(|&index| &rows[row_index(&model, index)].outpoint == id)
    {
        selection.set_selected(index);
    }
    let table = columns(&rows, &selection, unit);
    let currency = format::unit_name(&holdings.network, unit);
    let inspector = inspector::coin::view(&selection, rows.clone(), unit, currency, &toolbar.close);
    let content = gtk::Box::new(Vertical, 0);
    content.append(&toolbar.bar);
    let figures = balance::view(holdings, unit);
    content.append(&figures);
    content.append(&bar);
    content.append(&table::register(
        &table,
        &model,
        rows.is_empty(),
        Tab::Coins,
    ));
    content.append(&footer(&model, rows.clone(), unit, currency));
    let old = previous.map(|old| &old.sheet);
    let show_details = !rows.is_empty() && old.is_none_or(Sheet::show_details);
    let (view, panes) = layout(&content, &figures, &inspector, show_details);
    let sheet = Sheet {
        panes,
        table,
        selection,
        search,
        focus: toolbar.close.clone().upcast(),
    };
    sheet.connect(&toolbar, old);
    (
        view.upcast(),
        Register {
            sheet,
            reason,
            rows,
            network: holdings.network.clone(),
        },
    )
}

fn row_index(model: &gtk::FilterListModel, position: u32) -> usize {
    model
        .item(position)
        .and_downcast::<glib::BoxedAnyObject>()
        .expect("coin row")
        .borrow::<Row>()
        .index
}

pub(super) fn path(coin: &Coin) -> String {
    match (&coin.account_type, &coin.path) {
        (Some(kind), Some(path)) => format!("{kind}{path}"),
        _ => "—".into(),
    }
}

fn short_id(id: &OutPoint) -> String {
    format!("{}:{}", &id.txid[..8], id.index)
}

fn search_text(coin: &Coin) -> String {
    let mut fields = vec![&coin.address[..], &coin.tx_label, &coin.address_label];
    fields.extend(coin.address_tags.iter().map(|t| t.name.as_str()));
    fields.extend(coin.locked_by.as_deref());
    format!(
        "{}\n{}\n{}:{}\n{}",
        fields.join("\n"),
        short_id(&coin.outpoint),
        coin.outpoint.txid,
        coin.outpoint.index,
        path(coin)
    )
    .to_lowercase()
}

fn filter_bar(
    search: &gtk::SearchEntry,
    reason: &gtk::DropDown,
    coins: &Arc<[Coin]>,
) -> (gtk::Box, gtk::FilterListModel) {
    let bar = gtk::Box::new(Horizontal, 10);
    bar.add_css_class("ledger-filters");
    bar.append(&label("Availability", "ledger-muted"));
    bar.append(reason);
    let clear = gtk::Button::with_label("Clear");
    clear.set_css_classes(&["flat", "ledger-clear"]);
    bar.append(&clear);
    let source = filters::indexed(coins, search_text);
    let filter = gtk::CustomFilter::default();
    let model = gtk::FilterListModel::new(Some(source), Some(filter.clone()));
    let coins = coins.clone();
    let update = glib::clone!(
        #[weak]
        search,
        #[weak]
        reason,
        #[weak]
        clear,
        move || {
            let Some(&(mode, ..)) = Filter::OPTIONS.get(reason.selected() as usize) else {
                return;
            };
            let words: Vec<_> = search
                .text()
                .split_whitespace()
                .map(str::to_lowercase)
                .collect();
            clear.set_sensitive(mode != Filter::All || !search.text().is_empty());
            let coins = coins.clone();
            filter.set_filter_func(move |item| {
                let row = item
                    .downcast_ref::<glib::BoxedAnyObject>()
                    .unwrap()
                    .borrow::<Row>();
                mode.matches(&coins[row.index])
                    && words.iter().all(|word| row.search.contains(word))
            });
        }
    );
    update();
    let refresh = update.clone();
    search.connect_changed(move |_| refresh());
    reason.connect_selected_notify(move |_| update());
    clear.connect_clicked(glib::clone!(
        #[weak]
        search,
        #[weak]
        reason,
        move |_| {
            reason.set_selected(0);
            search.set_text("");
            search.grab_focus();
        }
    ));
    (bar, model)
}

fn footer(model: &gtk::FilterListModel, rows: Arc<[Coin]>, unit: Unit, currency: &str) -> gtk::Box {
    let bar = gtk::Box::new(Horizontal, 14);
    bar.add_css_class("ledger-totals");
    let count = label("", "ledger-count");
    count.set_hexpand(true);
    let value = label("", "ledger-total");
    value.set_selectable(true);
    bar.append(&count);
    bar.append(&label("Total", "ledger-muted"));
    bar.append(&value);
    let currency = currency.to_owned();
    let update = move |model: &gtk::FilterListModel| {
        let n = model.n_items();
        let sum = (0..n)
            .map(|pos| u128::from(rows[row_index(model, pos)].value))
            .sum();
        let text = match rows.len() {
            1 if n == 1 => "1 coin".into(),
            1 => "0 of 1 coin".into(),
            total if n as usize == total => format!("{total} coins"),
            total => format!("{n} of {total} coins"),
        };
        count.set_text(&text);
        value.set_text(&format!("{} {currency}", format::total(sum, unit)));
    };
    update(model);
    model.connect_items_changed(move |model, _, _, _| update(model));
    bar
}

pub(super) fn status(c: &Coin) -> (&'static str, &'static str) {
    let name = match c.lock {
        Some(CoinLock::Transaction) => "Pending payment",
        Some(CoinLock::Replacement) => "Replacement",
        Some(CoinLock::User) => "Locked by you",
        Some(CoinLock::Tag) => "Locked by tag",
        Some(CoinLock::Tokens) => "Locked by tokens",
        None if c.immature => return ("Maturing", "ledger-unconfirmed"),
        None if c.spendable => return ("Spendable", "ledger-confirmed"),
        None => return ("Not spendable yet", "ledger-unconfirmed"),
    };
    (name, "ledger-waiting")
}

fn columns(rows: &Arc<[Coin]>, selection: &gtk::SingleSelection, unit: Unit) -> gtk::ColumnView {
    use table::column;
    let table = table::new_table(selection);
    column(
        &table,
        rows,
        "Coin",
        Some(121),
        "ledger-date",
        false,
        |label, c| {
            let id = &c.outpoint;
            label.set_text(&short_id(id));
            label.set_tooltip_text(Some(&format!("{}:{}", id.txid, id.index)));
        },
    );
    column(
        &table,
        rows,
        "Address",
        None,
        "ledger-user-label",
        false,
        |label, c| {
            label.set_text(if c.address_label.is_empty() {
                &c.address
            } else {
                &c.address_label
            });
            label.set_tooltip_text(Some(&c.address));
        },
    );
    column(
        &table,
        rows,
        "Path",
        Some(110),
        "ledger-date",
        false,
        |label, c| {
            let text = path(c);
            label.set_text(&text);
            label.set_tooltip_text(Some(&text));
        },
    );
    column(
        &table,
        rows,
        "Tags",
        Some(91),
        "ledger-tags",
        false,
        |label, c| {
            let tags = c
                .address_tags
                .iter()
                .map(|t| t.name.as_str())
                .collect::<Vec<_>>()
                .join(", ");
            label.set_text(if tags.is_empty() { "—" } else { &tags });
            label.set_tooltip_text((!tags.is_empty()).then_some(tags.as_str()));
        },
    );
    column(
        &table,
        rows,
        "Confirmations",
        Some(121),
        "ledger-number",
        true,
        |label, c| {
            label.set_text(&c.confirmations.to_string());
        },
    );
    column(
        &table,
        rows,
        "State",
        Some(152),
        "ledger-status",
        false,
        |label, c| {
            let (name, class) = status(c);
            label.set_text(name);
            label.set_css_classes(&["ledger-status", class]);
        },
    );
    let largest = rows.iter().map(|c| c.value).max().unwrap_or_default();
    let width = table
        .create_pango_layout(Some(&format::amount(largest, unit)))
        .pixel_size()
        .0;
    column(
        &table,
        rows,
        "Amount",
        Some(120.max(width + 40)),
        "ledger-number",
        true,
        move |label, c| {
            label.set_text(&format::amount(c.value, unit));
            label.add_css_class("ledger-balance");
            label.add_css_class("ledger-has-number");
        },
    );
    table::align_amount_headers(&table, 1);
    table
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_support::{funded_network, init, labels, support, widgets};

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn pending_coins_show_the_held_amount_and_link_to_the_payment_by_its_full_hash() {
        init();
        let (page, register) = view(
            &funded_network(),
            Unit::Sat,
            support::coin_rows().into(),
            Filter::Pending,
            None,
        );
        let text = labels(&page);
        assert!(
            text.windows(3)
                .any(|line| line == ["1 of 3 coins", "Total", "50 000 sat"])
        );
        let button = widgets::<gtk::Button>(&register.sheet.panes.sidebar().unwrap())
            .into_iter()
            .find(|b| b.action_name().as_deref() == Some("win.pending"))
            .unwrap();
        assert_eq!(
            button.action_target_value().unwrap().str(),
            Some("0000000000000000000000000000000000000000000000000000000000000007")
        );
    }

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn switching_units_keeps_the_filtered_coin_when_its_position_changes() {
        init();
        let mut rows = support::coin_rows();
        let (_page, old) = view(
            &funded_network(),
            Unit::Coin,
            rows.clone().into(),
            Filter::Unspendable,
            None,
        );
        old.sheet.selection.set_selected(1);
        rows.reverse();
        let (_page, new) = view(
            &funded_network(),
            Unit::Sat,
            rows.into(),
            Filter::All,
            Some(old),
        );
        assert_eq!(new.sheet.selection.n_items(), 2);
        assert_eq!(new.sheet.selection.selected(), 0);
        let text = labels(&new.sheet.panes.sidebar().unwrap());
        assert!(text.iter().any(|label| label == "Workshop funds"));
        assert!(text.iter().any(|label| label == "50 000 sat"));
    }

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn a_search_for_an_address_tag_explains_the_lock_without_naming_a_specific_locking_tag() {
        init();
        let (_page, register) = view(
            &funded_network(),
            Unit::Sat,
            support::coin_rows().into(),
            Filter::All,
            None,
        );
        register.sheet.search.set_text("reserve bip44/0/1");
        assert_eq!(register.sheet.selection.n_items(), 1);
        let text = labels(&register.sheet.panes.sidebar().unwrap());
        for expected in ["Locked by tag", "reserve", "2 000 sat", "Savings deposit"] {
            assert!(
                text.iter().any(|label| label == expected),
                "Missing {expected}"
            );
        }
    }

    #[test]
    fn search_recognizes_the_short_coin_identifier_shown_in_the_table() {
        let coins = support::coin_rows();
        assert!(search_text(&coins[2]).contains("a16ab47f:0"));
    }

    #[test]
    fn spendable_change_is_not_waiting_for_a_confirmation() {
        let coins = support::coin_rows();
        assert_eq!(status(&coins[0]).0, "Spendable");
        assert!(!Filter::Waiting.matches(&coins[0]));
    }

    #[test]
    fn a_mined_coin_waiting_for_maturity_is_in_the_not_spendable_yet_group() {
        let mut coins = support::coin_rows();
        let coin = &mut coins[1];
        coin.lock = None;
        coin.immature = true;
        coin.confirmations = 99;
        assert!(Filter::Waiting.matches(coin));
        assert_eq!(status(coin).0, "Maturing");
    }
}
