//! Unspent outputs in wallet order. A reason link from the overview opens
//! the same list with a filter, so clearing it always returns to all coins.

use super::{
    Row, Sheet, Tab, Toolbar, balance, filters, footer, format, inspector, label, layout, table,
};
use crate::screens::edit::Inline;
use crate::{format::Unit, state::coins::Filter};
use adw::prelude::*;
use gtk::{
    Orientation::{Horizontal, Vertical},
    glib,
};
use hw_client::{Coin, CoinLock, Network, OutPoint};
use std::{rc::Rc, sync::Arc};

pub struct Register {
    sheet: Sheet,
    reason: gtk::DropDown,
    rows: Arc<[Coin]>,
    pub edits: Rc<Inline>,
}

impl Register {
    pub fn selected(&self) -> Option<&Coin> {
        let row = self
            .sheet
            .selection
            .selected_item()?
            .downcast::<glib::BoxedAnyObject>()
            .ok()?;
        Some(&self.rows[row.borrow::<Row>().index])
    }
}

pub fn view(
    holdings: &Network,
    unit: Unit,
    rows: Arc<[Coin]>,
    initial: Filter,
    locks: crate::state::TagLocks,
    previous: Option<Register>,
) -> (gtk::Widget, Register) {
    let previous = previous
        .as_ref()
        .filter(|old| old.edits.network == holdings.network);
    let search = gtk::SearchEntry::builder()
        .placeholder_text("Search coins")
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
    let toolbar = Toolbar::new(holdings, unit, Tab::Coins, &search);
    let (bar, model) = filter_bar(&search, &reason, &rows);
    let selection = gtk::SingleSelection::new(Some(model.clone()));
    let mut restored = false;
    if let Some(old) = previous.and_then(Register::selected)
        && let Some(index) = (0..model.n_items())
            .find(|&index| rows[table::row_index(&model, index)].outpoint == old.outpoint)
    {
        selection.set_selected(index);
        restored = true;
    }
    let table = columns(&rows, &selection, unit);
    let currency = format::unit_name(&holdings.network, unit);
    let edits = Inline::new(&holdings.network, locks);
    let inspector = inspector::listing(
        &selection,
        rows.clone(),
        unit,
        currency,
        &toolbar.close,
        ("Coin details", "Select a coin to see its details."),
        {
            let edits = edits.clone();
            move |coin, amounts| inspector::coin_details(coin, amounts, &edits)
        },
    );
    let content = gtk::Box::new(Vertical, 0);
    content.append(&toolbar.bar);
    let figures = balance::view(holdings, unit);
    content.append(&figures);
    content.append(&bar);
    content.append(&table::register(&table, &model, Tab::Coins));
    content.append(&footer::listing(
        &model,
        rows.clone(),
        unit,
        currency,
        ("coin", "coins"),
        Some("Total"),
        |c| Some(c.value),
    ));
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
    sheet.connect(&toolbar, old, Some(&edits));
    if restored && let Some(old) = old {
        sheet.reopen(old);
    }
    (
        view.upcast(),
        Register {
            sheet,
            reason,
            rows,
            edits,
        },
    )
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
    let (model, clear) = filters::listing(
        filters::indexed(coins, search_text),
        coins,
        search,
        [reason],
        |[mode], coin| {
            Filter::OPTIONS
                .get(mode as usize)
                .is_some_and(|(filter, ..)| filter.matches(coin))
        },
    );
    bar.append(&clear);
    (bar, model)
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
        "Tags",
        Some(92),
        "ledger-tags",
        false,
        |label, c| super::tag::list(label, &c.address_tags),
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
    table::amount(&table, rows, "Amount", unit, |c| Some(c.value));
    table::align_amount_headers(&table, 1);
    table
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_support::{funded_network, init, labels, support, widgets};

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn the_coin_list_keeps_tags_beside_the_address_when_the_path_no_longer_fits() {
        init();
        let (page, register) = view(
            &funded_network(),
            Unit::Sat,
            support::coin_rows().into(),
            Filter::All,
            Default::default(),
            None,
        );
        let window = adw::Window::builder()
            .content(&page)
            .default_width(800)
            .default_height(480)
            .build();
        window.present();
        gtk::test_widget_wait_for_draw(&window);
        let header = register.sheet.table.first_child().unwrap();
        let visible: Vec<_> = widgets::<gtk::Label>(&header)
            .into_iter()
            .filter(WidgetExt::is_mapped)
            .map(|l| l.text())
            .collect();
        assert_eq!(
            visible,
            [
                "Coin",
                "Address",
                "Tags",
                "Confirmations",
                "State",
                "Amount"
            ]
        );
        window.close();
    }

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn pending_coins_show_the_held_amount_and_link_to_the_payment_by_its_full_hash() {
        init();
        let (page, register) = view(
            &funded_network(),
            Unit::Sat,
            support::coin_rows().into(),
            Filter::Pending,
            Default::default(),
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
            Default::default(),
            None,
        );
        old.sheet.selection.set_selected(1);
        rows.reverse();
        let (_page, new) = view(
            &funded_network(),
            Unit::Sat,
            rows.into(),
            Filter::All,
            Default::default(),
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
            Default::default(),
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
