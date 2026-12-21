//! The overview: the balance and its chart, a card for each network, what
//! needs the user, and the latest transactions.

use std::rc::Rc;

use adw::prelude::*;

use super::widgets::{self, Sign, amount, button, column, group, hbox, icon_badge, label, vbox};
use super::{App, Page, activity, transaction};
use crate::format;
use crate::model::{Attention, Filter, Network, attention};

pub fn page(app: &Rc<App>) -> adw::NavigationPage {
    let networks = app.portfolio().networks.clone();
    let column = column();
    match networks.first() {
        None => column.append(&no_addresses(app)),
        Some(&first) => {
            let hero = vbox(0);
            hero.append(&balance_card(app, first));
            column.append(&hero);
            if networks.len() > 1 {
                column.append(&network_cards(app, &networks, &hero));
            }
            column.append(&needs_attention(app));
            column.append(&latest(app));
        }
    }
    widgets::page("Overview", &column).page
}

fn no_addresses(app: &Rc<App>) -> adw::StatusPage {
    let receive = button("Give Out an Address", &["pill", "suggested-action"]);
    receive.set_halign(gtk::Align::Center);
    let weak = Rc::downgrade(app);
    receive.connect_clicked(move |_| {
        if let Some(app) = weak.upgrade() {
            app.show(Page::Receive);
        }
    });
    adw::StatusPage::builder()
        .icon_name("network-receive-symbolic")
        .title("No addresses yet")
        .description(format!(
            "{} has no address on any network. Its first address is the start of its history.",
            app.portfolio().name
        ))
        .child(&receive)
        .build()
}

/// The balance on a network as a large figure, what can be spent of it,
/// and the chart of the balance
fn balance_card(app: &Rc<App>, network: Network) -> gtk::Box {
    let (holdings, history) = {
        let portfolio = app.portfolio();
        (
            portfolio.holdings(network),
            portfolio.balance_history(network),
        )
    };
    let title = label(
        &format!("Balance on {} · {}", network.chain(), network.name()),
        &["caption-heading", "dim-label"],
    );
    title.set_hexpand(true);
    let top = hbox(8);
    top.append(&title);
    top.append(&page_button(
        app,
        "Receive",
        Page::Receive,
        &["pill", "small-pill"],
    ));
    top.append(&page_button(
        app,
        "Send",
        Page::Send,
        &["pill", "small-pill", "suggested-action"],
    ));

    let figure = amount(app, holdings.total, network, Sign::None);
    figure.add_css_class("hero-amount");
    figure.set_xalign(0.0);

    let chips = hbox(18);
    chips.append(&chip(app, "ok", "spendable", holdings.spendable, network));
    chips.append(&chip(
        app,
        "warning",
        "unspendable",
        holdings.unspendable(),
        network,
    ));
    chips.append(&label(
        &format::plural(holdings.coins as i64, "coin"),
        &["caption", "dim-label"],
    ));

    let card = vbox(10);
    card.add_css_class("card");
    card.add_css_class("balance-card");
    card.append(&top);
    card.append(&figure);
    card.append(&chips);
    let now = app.data().now;
    card.append(&widgets::balance_chart(app, network, history, now));
    card
}

fn page_button(app: &Rc<App>, text: &str, page: Page, classes: &[&str]) -> gtk::Button {
    let button = button(text, classes);
    let weak = Rc::downgrade(app);
    button.connect_clicked(move |_| {
        if let Some(app) = weak.upgrade() {
            app.show(page);
        }
    });
    button
}

/// A coloured dot, a word and an amount
fn chip(app: &Rc<App>, dot: &str, word: &str, sat: u64, network: Network) -> gtk::Box {
    let mark = gtk::Box::new(gtk::Orientation::Horizontal, 0);
    mark.set_css_classes(&["dot", dot]);
    mark.set_valign(gtk::Align::Center);
    let value = amount(app, sat, network, Sign::None);
    value.add_css_class("caption");
    let chip = hbox(6);
    chip.append(&mark);
    chip.append(&label(word, &["caption", "dim-label"]));
    chip.append(&value);
    chip
}

/// A card for each network. The chosen one fills the balance card.
fn network_cards(app: &Rc<App>, networks: &[Network], hero: &gtk::Box) -> gtk::Box {
    let cards = hbox(12);
    cards.set_homogeneous(true);
    let mut first: Option<gtk::ToggleButton> = None;
    for &network in networks {
        let holdings = app.portfolio().holdings(network);
        let name = hbox(6);
        name.append(&label(network.name(), &["heading"]));
        name.append(&label(network.chain(), &["caption", "dim-label"]));
        let total = amount(app, holdings.total, network, Sign::None);
        total.add_css_class("title-4");
        total.set_xalign(0.0);
        let content = vbox(4);
        content.append(&name);
        content.append(&total);
        content.append(&label(
            &format!(
                "{}, {} spendable",
                format::plural(holdings.coins as i64, "coin"),
                format::amount(holdings.spendable, app.unit(), network)
            ),
            &["caption", "dim-label"],
        ));
        let card = gtk::ToggleButton::builder().child(&content).build();
        card.add_css_class("network-card");
        card.set_group(first.as_ref());
        card.set_active(first.is_none());
        let (weak, hero) = (Rc::downgrade(app), hero.downgrade());
        card.connect_toggled(move |card| {
            let (Some(app), Some(hero)) = (weak.upgrade(), hero.upgrade()) else {
                return;
            };
            if card.is_active() {
                if let Some(old) = hero.first_child() {
                    hero.remove(&old);
                }
                hero.append(&balance_card(&app, network));
            }
        });
        first.get_or_insert(card.clone());
        cards.append(&card);
    }
    cards
}

/// What needs the user, each with the button that does it
fn needs_attention(app: &Rc<App>) -> adw::PreferencesGroup {
    let group = group("Needs Attention");
    let items = {
        let data = app.data();
        attention(&data, data.portfolio(app.active()))
    };
    if items.is_empty() {
        let row = adw::ActionRow::builder()
            .title("Nothing needs you")
            .subtitle("Every payment is sent, tagged and synced.")
            .build();
        row.add_prefix(&icon_badge("object-select-symbolic", "incoming"));
        group.add(&row);
    }
    for item in items {
        group.add(&attention_row(app, item));
    }
    group
}

/// What a button of an attention row does to the app
type AppAction = Box<dyn Fn(&Rc<App>)>;

fn attention_row(app: &Rc<App>, item: Attention) -> adw::ActionRow {
    let row = adw::ActionRow::builder().use_markup(false).build();
    let weak = Rc::downgrade(app);
    let act = |text: &str, suggested: bool, run: AppAction| {
        let classes: &[&str] = if suggested {
            &["suggested-action"]
        } else {
            &[]
        };
        let action = button(text, classes);
        let weak = weak.clone();
        action.connect_clicked(move |_| {
            if let Some(app) = weak.upgrade() {
                run(&app);
            }
        });
        row.add_suffix(&action);
    };
    let tx_title = |id: &str| {
        let data = app.data();
        let tx = data.portfolio(app.active()).transaction(id).cloned();
        tx.map(|tx| (format!("“{}”", data.title_of(&tx)), tx))
    };
    match item {
        Attention::NotSigned(id) => {
            let Some((title, tx)) = tx_title(&id) else {
                return row;
            };
            row.set_title(&format!("{title} waits for a signature"));
            row.set_subtitle(&format!(
                "Prepared at {} · {}",
                format::clock(tx.time),
                format::short_id(&id)
            ));
            row.add_prefix(&icon_badge("document-edit-symbolic", "pending"));
            let export = id.clone();
            act(
                "Export…",
                false,
                Box::new(move |app| transaction::export(app, &export)),
            );
            act(
                "Sign…",
                true,
                Box::new(move |app| transaction::sign(app, &id)),
            );
        }
        Attention::NotSent(id) => {
            let Some((title, tx)) = tx_title(&id) else {
                return row;
            };
            row.set_title(&format!("{title} is signed and not sent"));
            row.set_subtitle(&format!(
                "Signed on {} · {}",
                format::date(tx.time),
                format::short_id(&id)
            ));
            row.add_prefix(&icon_badge("mail-send-symbolic", "pending"));
            act(
                "Send",
                true,
                Box::new(move |app| transaction::send_signed(app, &id)),
            );
        }
        Attention::Untagged(count) => {
            row.set_title(&format!(
                "{} have no tag",
                format::plural(count as i64, "transaction")
            ));
            row.set_subtitle("A tag sorts a payment for your accounts and reports.");
            row.add_prefix(&icon_badge("user-bookmarks-symbolic", "outgoing"));
            act(
                "Sort Them",
                false,
                Box::new(|app| app.show_activity(Filter::Untagged)),
            );
        }
        Attention::NotSynced(network, days) => {
            row.set_title(&format!(
                "{} last synced {} ago",
                network.name(),
                format::plural(days, "day")
            ));
            row.set_subtitle("Its balance and its coins may be out of date.");
            row.add_prefix(&icon_badge("view-refresh-symbolic", "warning"));
            act("Sync", false, Box::new(|app| app.sync()));
        }
    }
    row
}

fn latest(app: &Rc<App>) -> adw::PreferencesGroup {
    let group = group("Latest Transactions");
    let all = button("See All", &["flat"]);
    let weak = Rc::downgrade(app);
    all.connect_clicked(move |_| {
        if let Some(app) = weak.upgrade() {
            app.show(Page::Activity);
        }
    });
    group.set_header_suffix(Some(&all));
    let (txs, balances) = {
        let portfolio = app.portfolio();
        let txs: Vec<_> = portfolio
            .newest_first()
            .into_iter()
            .take(5)
            .cloned()
            .collect();
        (txs, portfolio.balances_after())
    };
    for tx in &txs {
        group.add(&activity::row(app, tx, balances.get(&tx.id).copied(), true));
    }
    group
}
