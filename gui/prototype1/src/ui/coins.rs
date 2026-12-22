//! The coins of the portfolio, each with a switch that locks it, as
//! `lockcoin` and `unlockcoin` do. A coin that a tag or a pending
//! transaction locks says so, and only that tag or transaction frees it.

use std::rc::Rc;

use adw::prelude::*;

use super::App;
use super::widgets::{self, Sign, amount, column, group, tag_pills};
use crate::format;
use crate::model::{Coin, Lock, Network};

pub fn page(app: &Rc<App>) -> adw::NavigationPage {
    let column = column();
    let (networks, coins) = {
        let portfolio = app.portfolio();
        (portfolio.networks.clone(), portfolio.coins.clone())
    };
    if coins.is_empty() {
        column.append(
            &adw::StatusPage::builder()
                .icon_name("view-grid-symbolic")
                .title("No coins")
                .description("A payment to an address of this portfolio becomes a coin here.")
                .build(),
        );
    }
    for network in networks {
        let of_network: Vec<&Coin> = coins.iter().filter(|c| c.network == network).collect();
        if !of_network.is_empty() {
            column.append(&network_group(app, network, &of_network));
        }
    }
    widgets::page("Coins", &column).page
}

fn network_group(app: &Rc<App>, network: Network, coins: &[&Coin]) -> adw::PreferencesGroup {
    let holdings = app.portfolio().holdings(network);
    let group = group(&format!("{} · {}", network.name(), network.chain()));
    group.set_description(Some(&format!(
        "{}, {} locked. The switch locks a coin, so that no payment spends it.",
        format::plural(coins.len() as i64, "coin"),
        coins.iter().filter(|c| c.lock != Lock::Free).count()
    )));
    let total = amount(app, holdings.total, network, Sign::None);
    total.add_css_class("heading");
    group.set_header_suffix(Some(&total));
    for coin in coins {
        group.add(&coin_row(app, coin));
    }
    group
}

/// Why a coin cannot be spent, if it cannot
fn lock_words(coin: &Coin) -> Option<String> {
    match &coin.lock {
        Lock::Free if coin.spendable() => None,
        Lock::Free => Some("unconfirmed payment from others".into()),
        Lock::ByUser => Some("locked".into()),
        Lock::ByTag(tag) => Some(format!("locked by tag {tag}")),
        Lock::ByPending(short) => Some(format!("locked by pending {short}")),
    }
}

fn subtitle(coin: &Coin) -> String {
    let mut parts = vec![
        format::cut_address(&coin.address),
        coin.path.clone(),
        format::plural(coin.confirmations, "confirmation"),
    ];
    parts.extend(lock_words(coin));
    parts.join(" · ")
}

fn coin_row(app: &Rc<App>, coin: &Coin) -> adw::ActionRow {
    let outpoint = format!("{}:{}", format::short_id(&coin.txid), coin.index);
    let row = adw::ActionRow::builder()
        .title(&outpoint)
        .subtitle(subtitle(coin))
        .use_markup(false)
        .build();
    row.add_css_class("coin-row");
    if !coin.tags.is_empty() {
        row.add_suffix(&tag_pills(app, &coin.tags));
    }
    row.add_suffix(&amount(app, coin.amount, coin.network, Sign::None));
    let switch = gtk::Switch::builder()
        .active(coin.lock != Lock::Free)
        .valign(gtk::Align::Center)
        .tooltip_text("Lock the coin")
        .build();
    // Only a tag or the pending transaction frees a coin that it locks
    switch.set_sensitive(matches!(coin.lock, Lock::Free | Lock::ByUser));
    let (weak, txid, index, row_weak) = (
        Rc::downgrade(app),
        coin.txid.clone(),
        coin.index,
        row.downgrade(),
    );
    switch.connect_active_notify(move |switch| {
        let (Some(app), Some(row)) = (weak.upgrade(), row_weak.upgrade()) else {
            return;
        };
        let lock = if switch.is_active() {
            Lock::ByUser
        } else {
            Lock::Free
        };
        set_lock(&app, &txid, index, lock.clone(), &row);
        let undo = switch.downgrade();
        let words = if lock == Lock::Free {
            "unlocked"
        } else {
            "locked"
        };
        app.toast_with_undo(
            &format!("Coin {}:{index} is {words}", format::short_id(&txid)),
            move || {
                if let Some(switch) = undo.upgrade() {
                    switch.set_active(!switch.is_active());
                }
            },
        );
    });
    row.add_suffix(&switch);
    row
}

fn set_lock(app: &App, txid: &str, index: u32, lock: Lock, row: &adw::ActionRow) {
    let mut changed = None;
    app.update_portfolio(|p| {
        if let Some(coin) = p
            .coins
            .iter_mut()
            .find(|c| c.txid == txid && c.index == index)
        {
            coin.lock = lock;
            changed = Some(coin.clone());
        }
    });
    if let Some(coin) = changed {
        row.set_subtitle(&subtitle(&coin));
    }
}
