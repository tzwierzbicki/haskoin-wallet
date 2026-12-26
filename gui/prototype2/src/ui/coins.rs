//! The coins of a network: a row for each, with what locks it, and their
//! total at the bottom. The inspector shows the coin, and locks or
//! unlocks it.

use std::rc::Rc;

use adw::prelude::*;

use super::network::{TABLES_NARROW, TabView};
use super::table::{Align, Cell, Table, Width, tag_cell};
use super::widgets::{
    self, Fields, button, copy_button, hbox, inspector_head, inspector_part, label, markup, spacer,
    vbox,
};
use super::{App, View};
use crate::format;
use crate::model::{Coin, CoinState, Lock, Network};

/// A coin and what the table shows of its address
#[derive(Clone)]
struct Row {
    coin: Coin,
    tag: Option<(String, &'static str, usize)>,
}

fn rows(app: &App, network: Network) -> Vec<Row> {
    let (data, portfolio) = (app.data(), app.portfolio());
    let mut coins: Vec<&Coin> = portfolio
        .coins
        .iter()
        .filter(|c| c.network == network)
        .collect();
    // The order of hw coins: unconfirmed first, then the newest
    coins.sort_by_key(|c| (c.confirmations > 0, c.confirmations));
    coins
        .into_iter()
        .map(|coin| {
            let tags = portfolio
                .address(&coin.address)
                .map(|a| a.tags.clone())
                .unwrap_or_default();
            let tag = tags.first().map(|name| {
                let class = data.tag(name).map_or("tag-plain", |t| t.colour.css_class());
                (name.clone(), class, tags.len() - 1)
            });
            Row {
                coin: coin.clone(),
                tag,
            }
        })
        .collect()
}

/// The coins of a network, with their total under the table
pub fn view(app: &Rc<App>, network: Network) -> TabView {
    let rows = rows(app, network);
    let total: u64 = rows.iter().map(|r| r.coin.amount).sum();
    let count = rows.len();
    let table = Table::new(rows, true);
    let unit = app.unit();
    table.column("Coin", Width::Fixed(128), Align::Start, |row: &Row| {
        Cell::text(row.coin.short_id()).mono()
    });
    table.column("Address", Width::Fill, Align::Start, |row: &Row| {
        Cell::text(format::cut_address(&row.coin.address)).mono()
    });
    let path = table.column("Path", Width::Fixed(108), Align::Start, |row: &Row| {
        Cell::text(&row.coin.path).mono()
    });
    let confirmations = table.column(
        "Confirmations",
        Width::Fixed(120),
        Align::End,
        |row: &Row| Cell::text(format::confirmations(row.coin.confirmations)).class("numeric"),
    );
    let tag = table.column("Tag", Width::Fixed(112), Align::Start, |row: &Row| {
        let tag = row.tag.as_ref();
        tag_cell(
            tag.map(|t| t.0.as_str()),
            tag.map(|t| t.1),
            tag.map_or(0, |t| t.2),
        )
    });
    table.column("State", Width::Fixed(158), Align::Start, |row: &Row| {
        state_cell(row.coin.state())
    });
    table.column("Amount", Width::Fixed(120), Align::End, move |row: &Row| {
        Cell::figure(row.coin.amount, unit)
    });

    let totals = hbox(12);
    totals.add_css_class("table-totals");
    totals.append(&label(
        &format::plural(count as i64, "coin"),
        &["dim-label"],
    ));
    totals.append(&spacer());
    totals.append(&label("Total", &["total"]));
    totals.append(&markup(
        &format::figure_markup(total, unit),
        &["numeric", "total"],
    ));
    let widget = vbox(0);
    widget.append(&table.scrolled());
    widget.append(&totals);

    let view = View::of_table(
        app,
        &table,
        &widget,
        "Coins",
        |row| format!("coin:{}", outpoint(&row.coin)),
        |app, row| {
            app.set_selected_tx(None);
            match row {
                Some(row) => inspect_coin(app, &row.coin),
                None => {
                    app.show_details("Coin", &label("No coin is selected.", &["dim-label"]), &[])
                }
            }
        },
    );
    TabView {
        view,
        leaving: vec![
            (TABLES_NARROW, path),
            (TABLES_NARROW, tag),
            (690, confirmations),
        ],
    }
}

fn outpoint(coin: &Coin) -> String {
    format!("{}:{}", coin.txid, coin.index)
}

/// The state in the words of hw coins, with the marks of the ledger: an
/// amber dot for a pending transaction that waits for the user, a hollow
/// one for a payment that waits for a block
fn state_cell(state: CoinState) -> Cell {
    let cell = Cell::text(capitalized(state.words()));
    match state {
        CoinState::Spendable => cell,
        CoinState::LockedByTx => cell.mark("status-waiting").class("waiting"),
        CoinState::NotSpendableYet => cell.mark("status-unconfirmed"),
        CoinState::LockedByYou | CoinState::LockedByTag => cell.dim(),
    }
}

fn capitalized(words: &str) -> String {
    let mut chars = words.chars();
    chars
        .next()
        .map(|first| first.to_uppercase().chain(chars).collect())
        .unwrap_or_default()
}

fn inspect_coin(app: &Rc<App>, coin: &Coin) {
    let data = app.data();
    let portfolio = app.portfolio();
    let tx = portfolio.transaction(&coin.txid);
    let title = tx.map_or_else(|| coin.short_id(), |tx| data.title_of(app.active(), tx));
    let amount = widgets::amount(coin.amount, app.unit(), coin.network);
    amount.add_css_class("inspector-amount");
    let body = vbox(0);
    body.append(&inspector_head(&title, &amount));
    let fields = Fields::new();
    fields.text("State", &capitalized(coin.state().words()));
    if let Lock::ByPending(short) = &coin.lock {
        // The pending transaction by its title, then its short id
        let portfolio = app.portfolio();
        let pending = portfolio
            .transactions
            .iter()
            .find(|tx| format::short_id(&tx.id) == short.as_str());
        let title = pending.map(|tx| app.data().title_of(app.active(), tx));
        let line = hbox(8);
        line.append(&label(
            title.as_deref().unwrap_or("A pending transaction"),
            &[],
        ));
        line.append(&label(short, &["monospace", "dim-label"]));
        fields.widget("Locked by", &line);
    }
    if let Lock::ByTag(tag) = &coin.lock {
        fields.widget("Locked by tag", &widgets::tag_chip(app, tag));
    }
    fields.text("Confirmations", &coin.confirmations.to_string());
    fields.mono("Short id", &coin.short_id());
    let full = widgets::mono_label(&outpoint(coin));
    fields.with_button("Coin", &full, &copy_button(app, &outpoint(coin), "coin"));
    body.append(&inspector_part("Details", &fields.widget));
    let held = Fields::new();
    held.mono("Address", &coin.address);
    held.mono("Path", &coin.path);
    let address = portfolio.address(&coin.address);
    held.text(
        "Label",
        address.and_then(|a| a.label.as_deref()).unwrap_or("none"),
    );
    let tags = address.map(|a| a.tags.clone()).unwrap_or_default();
    drop((data, portfolio));
    held.widget("Tags", &widgets::tag_chips(app, &tags));
    body.append(&inspector_part("Address", &held.widget));
    let actions = lock_button(app, coin).into_iter().collect::<Vec<_>>();
    app.show_details("Coin", &body, &actions);
}

/// Lock a free coin, or unlock one locked by the user, as `lockcoin` and
/// `unlockcoin` do. The other locks have their own way out.
fn lock_button(app: &Rc<App>, coin: &Coin) -> Option<gtk::Button> {
    let lock = match coin.lock {
        Lock::Free => Lock::ByUser,
        Lock::ByUser => Lock::Free,
        _ => return None,
    };
    let text = if lock == Lock::Free { "Unlock" } else { "Lock" };
    let action = button(text, &[]);
    let (weak, txid, index) = (Rc::downgrade(app), coin.txid.clone(), coin.index);
    action.connect_clicked(move |_| {
        let Some(app) = weak.upgrade() else { return };
        app.update_portfolio(|p| {
            let coin = p
                .coins
                .iter_mut()
                .find(|c| c.txid == txid && c.index == index);
            if let Some(coin) = coin {
                coin.lock = lock.clone();
            }
        });
        let done = if lock == Lock::Free {
            "unlocked"
        } else {
            "locked"
        };
        app.toast(&format!("The coin is {done}"));
    });
    Some(action)
}
