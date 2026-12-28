//! Show the balances supplied by hw. An unsynced network has no known total.

mod activity;
mod monthly;

use adw::prelude::*;
use gtk::Orientation::{Horizontal, Vertical};
use hw_client::{CoinBalance, Network, Overview, Portfolio};
use std::collections::BTreeMap;

use super::{flexible, label, network_icon, status, wrapped};
use crate::{
    format::{Unit, amount, network_name, unit_name},
    state::{Page, State, activity::Activity},
};

fn icon(network: &str, size: i32) -> gtk::Image {
    gtk::Image::builder()
        .paintable(&network_icon(network))
        .pixel_size(size)
        .build()
}

fn open(network: &str, action: &str) -> gtk::Button {
    gtk::Button::builder()
        .action_name(action)
        .action_target(&network.to_variant())
        .build()
}

pub fn navigation(state: &State) -> gtk::ScrolledWindow {
    let list = gtk::Box::new(Vertical, 3);
    list.add_css_class("navigation");
    list.append(&label("PORTFOLIO", "section-name"));
    let page = state.snapshot.as_ref().map(|s| &s.page);
    let item = |name: &str, action: &str, icon: &str, current: bool| {
        let button = gtk::Button::builder()
            .action_name(action)
            .css_classes(["flat"])
            .build();
        let row = gtk::Box::new(Horizontal, 12);
        row.append(&gtk::Image::from_icon_name(icon));
        row.append(&label(name, "nav-label"));
        button.set_child(Some(&row));
        if current {
            button.add_css_class("current");
        }
        list.append(&button);
    };
    item(
        "Overview",
        "win.overview",
        "view-grid-symbolic",
        matches!(page, Some(Page::Overview(..))),
    );
    if let Some(portfolio) = state.active().filter(|p| !p.networks.is_empty()) {
        list.append(&label("NETWORKS", "section-name"));
        for n in &portfolio.networks {
            let item = gtk::Box::new(Horizontal, 10);
            item.append(&icon(&n.network, 16));
            let text = gtk::Box::new(Vertical, 2);
            let name = label(network_name(&n.network), "nav-label");
            name.set_wrap(true);
            text.append(&name);
            text.append(&label(&balance(n, state.display_unit()), "subtle"));
            item.append(&text);
            if n.synced || n.addresses > 0 {
                let button = open(
                    &n.network,
                    if n.synced {
                        "win.network"
                    } else {
                        "win.addresses"
                    },
                );
                button.add_css_class("flat");
                if state.network() == Some(&n.network) {
                    button.add_css_class("current");
                }
                button.set_child(Some(&item));
                list.append(&button);
            } else {
                item.add_css_class("nav-inactive");
                list.append(&item);
            }
        }
    }
    list.append(&label("DIRECTORIES", "section-name"));
    item(
        "Contacts",
        "win.contacts",
        "system-users-symbolic",
        matches!(page, Some(Page::Contacts(_))),
    );
    item(
        "Tags",
        "win.tags",
        "user-bookmarks-symbolic",
        matches!(page, Some(Page::Tags(_))),
    );
    list.append(&label("ACCOUNTING", "section-name"));
    item(
        "Reports",
        "win.reports",
        "x-office-spreadsheet-symbolic",
        matches!(page, Some(Page::Reports(_))),
    );
    gtk::ScrolledWindow::builder()
        .hscrollbar_policy(gtk::PolicyType::Never)
        .css_classes(["sidebar-surface"])
        .child(&list)
        .build()
}

fn balance(n: &Network, unit: Unit) -> String {
    if n.synced {
        format!(
            "{} {}",
            amount(n.balance.total, unit),
            unit_name(&n.network, unit)
        )
    } else {
        "Not synced".into()
    }
}

pub use monthly::Charts;

pub fn view(
    data: &Overview,
    balances: &BTreeMap<String, CoinBalance>,
    activity: Result<&Activity, &String>,
    charts: &mut Charts,
) -> gtk::Widget {
    let unit = charts.unit;
    if data.portfolios.is_empty() {
        return status(
            "No portfolios yet",
            "Create or import a portfolio with hw, then select Refresh.",
            "folder-open-symbolic",
        );
    }
    let body = gtk::Box::new(Vertical, 0);
    let active = data.portfolios.iter().find(|p| p.active);
    let heading = gtk::Box::new(Horizontal, 12);
    heading.add_css_class("page-heading");
    heading.append(&label("Portfolio overview", "title-1"));
    if let Some(p) = active {
        let detail = if p.description.is_empty() {
            &p.name
        } else {
            &p.description
        };
        let caption = flexible(detail, "subtle");
        caption.set_xalign(1.);
        heading.append(&caption);
    }
    body.append(&heading);
    let fold = adw::Breakpoint::new(adw::BreakpointCondition::parse("max-width: 840sp").unwrap());
    match active {
        Some(p) if !p.networks.is_empty() => {
            for pair in p.networks.chunks(2) {
                let row = gtk::Box::new(Horizontal, 0);
                row.set_homogeneous(true);
                row.set_vexpand(false);
                for network in pair {
                    let history = network.synced.then(|| charts.history(network));
                    row.append(&panel(
                        network,
                        balances.get(&network.network),
                        unit,
                        data.offline_networks.contains(&network.network),
                        history,
                    ));
                }
                fold.add_setter(&row, "orientation", Some(&Vertical.to_value()));
                fold.add_setter(&row, "homogeneous", Some(&false.to_value()));
                body.append(&row);
            }
            if p.networks.iter().any(|n| n.synced) {
                match activity {
                    Ok(data) => {
                        body.append(&activity::view(data, unit, &fold, &charts.panel));
                    }
                    Err(reason) => {
                        body.append(&charts.panel);
                        let warning = wrapped(
                            &format!("Activity unavailable. {reason} Select Refresh to try again."),
                            "notice",
                        );
                        body.append(&warning);
                    }
                }
            }
        }
        Some(_) => body.append(&label(
            "No networks are visible for this portfolio.",
            "notice",
        )),
        None => body.append(&label(
            "Select an active portfolio in hw, then refresh.",
            "notice",
        )),
    }
    body.append(&directory(&data.portfolios));
    let scroll = gtk::ScrolledWindow::builder()
        .child(&body)
        .vexpand(true)
        .build();
    let page = adw::BreakpointBin::builder()
        .width_request(470)
        .height_request(180)
        .child(&scroll)
        .build();
    page.add_breakpoint(fold);
    page.upcast()
}

fn coins(network: &str, reason: &str) -> gtk::Button {
    gtk::Button::builder()
        .action_name("win.coins")
        .action_target(&(network, reason).to_variant())
        .build()
}

fn panel(
    n: &Network,
    breakdown: Option<&CoinBalance>,
    unit: Unit,
    offline: bool,
    history: Option<adw::Bin>,
) -> gtk::Box {
    let card = gtk::Box::new(Vertical, 14);
    card.add_css_class("balance-panel");
    let title = adw::WrapBox::builder()
        .child_spacing(10)
        .line_spacing(10)
        .build();
    let heading = gtk::Box::new(Horizontal, 10);
    heading.set_hexpand(true);
    heading.append(&icon(&n.network, 24));
    let name = label(network_name(&n.network), "title-3");
    name.set_hexpand(true);
    name.set_wrap(true);
    heading.append(&name);
    if offline {
        heading.append(&label("Offline", "subtle"));
    }
    title.append(&heading);
    card.append(&title);

    let addresses = open(&n.network, "win.addresses");
    addresses.set_label(&format!("Addresses   {}", n.addresses));
    addresses.add_css_class("transactions");
    addresses.set_valign(gtk::Align::Center);
    if !n.synced {
        card.append(&label("Not synced", "unknown"));
        let hint = label(
            if offline {
                "This network is offline. Configure a server in hw before syncing. Existing addresses are available."
            } else {
                "Run a sync in hw, then refresh to see the balance and transactions."
            },
            "subtle",
        );
        hint.set_wrap(true);
        hint.set_max_width_chars(40);
        card.append(&hint);
        title.append(&addresses);
        return card;
    }

    let b = &n.balance;
    let transactions = open(&n.network, "win.network");
    transactions.set_label("Transactions");
    transactions.add_css_class("transactions");
    let links = gtk::Box::new(Horizontal, 8);
    links.append(&transactions);
    let all = coins(&n.network, "all");
    all.set_label(&format!("Coins   {}", b.coins));
    all.add_css_class("transactions");
    links.append(&all);
    links.append(&addresses);
    title.append(&links);

    let currency = unit_name(&n.network, unit);
    let value = gtk::Box::new(Horizontal, 8);
    value.set_hexpand(true);
    value.append(&label(&amount(b.total, unit), "total"));
    value.append(&label(currency, "subtle"));
    if let Some(history) = history {
        value.append(&history);
    }
    card.append(&value);
    let meter = gtk::ProgressBar::new();
    if b.total > 0 {
        meter.set_fraction((b.spendable as f64 / b.total as f64).min(1.));
    }
    meter.set_tooltip_text(Some("Spendable share of the total balance"));
    card.append(&meter);
    card.append(&availability(n, breakdown, unit));

    // Confirmation and spendability are separate views of the same funds.
    let chain = adw::WrapBox::builder()
        .child_spacing(18)
        .line_spacing(8)
        .css_classes(["chain-balances"])
        .build();
    for (name, value) in [("Confirmed", b.confirmed), ("Unconfirmed", b.unconfirmed)] {
        let pair = gtk::Box::new(Vertical, 3);
        pair.set_hexpand(true);
        pair.append(&label(name, "subtle"));
        pair.append(&label(
            &format!("{} {currency}", amount(value, unit)),
            "figure",
        ));
        chain.append(&pair);
    }
    chain.set_vexpand(true);
    chain.set_valign(gtk::Align::End);
    card.append(&chain);
    card
}

fn availability(n: &Network, breakdown: Option<&CoinBalance>, unit: Unit) -> gtk::Box {
    let lines = gtk::Box::new(Vertical, 0);
    let row = |name: &str, value, class: &str, reason: Option<&str>| {
        let line = gtk::Box::new(Horizontal, 8);
        let caption = label(name, "subtle");
        line.append(&caption);
        let figure = label(&amount(value, unit), class);
        figure.set_hexpand(true);
        figure.set_xalign(1.);
        if let Some(reason) = reason.filter(|_| value != 0) {
            let arrow = gtk::Image::from_icon_name("go-next-symbolic");
            arrow.set_pixel_size(12);
            line.append(&arrow);
            let button = coins(&n.network, reason);
            button.set_css_classes(&["flat", "balance-row"]);
            button.set_tooltip_text(Some(&format!("Show coins · {name}")));
            if reason != "unspendable" {
                button.add_css_class("lock-reason");
            }
            button.set_child(Some(&line));
            lines.append(&button);
        } else {
            line.add_css_class("balance-row");
            lines.append(&line);
        }
        line.append(&figure);
        line.append(&label(unit_name(&n.network, unit), "subtle"));
    };
    row("Spendable", n.balance.spendable, "spendable", None);
    // An empty synced network may have no group in the balances listing.
    row(
        "Unspendable",
        breakdown.map_or(0, |b| b.unspendable),
        "figure",
        Some("unspendable"),
    );
    if let Some(b) = breakdown {
        for (name, value, reason) in [
            ("Pending payments", b.locked_by_tx, "pending"),
            ("Locked by you", b.locked_by_user, "user"),
            ("Locked by tag", b.locked_by_tag, "tag"),
            ("Locked by tokens", b.locked_by_tokens, "tokens"),
            ("Not spendable yet", b.not_spendable_yet, "waiting"),
        ] {
            if value != 0 {
                row(name, value, "lock-amount", Some(reason));
            }
        }
    }
    lines
}

fn directory(portfolios: &[Portfolio]) -> gtk::Box {
    let list = gtk::Box::new(Vertical, 0);
    list.append(&label("Portfolios", "list-title"));
    for p in portfolios {
        let row = gtk::Box::new(Horizontal, 15);
        row.add_css_class("portfolio-row");
        row.append(&gtk::Image::from_icon_name("folder-symbolic"));
        let text = gtk::Box::new(Vertical, 2);
        text.append(&flexible(&p.name, "heading"));
        if !p.description.is_empty() {
            text.append(&flexible(&p.description, "subtle"));
        }
        row.append(&text);
        if p.active {
            let badge = label("Active", "active-badge");
            badge.set_valign(gtk::Align::Center);
            row.append(&badge);
        }
        row.append(&label(
            &format!("wallet{}  ·  portfolio{}", p.wallet, p.portfolio),
            "subtle",
        ));
        list.append(&row);
    }
    list
}

#[cfg(test)]
mod tests {
    use super::{Unit, panel};
    use crate::test_support::{funded_network, labels, network, support, widgets};
    use adw::prelude::*;

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn a_synced_zero_has_a_known_balance_and_an_empty_coin_list() {
        let mut btc = network();
        btc.balance.total = 0;
        btc.balance.spendable = 0;
        btc.balance.confirmed = 0;
        btc.balance.coins = 0;
        let card = panel(&btc, None, Unit::Sat, false, None);
        let text = labels(&card);
        assert!(
            text.windows(3)
                .any(|line| line == ["Spendable", "0", "sat"])
        );
        assert!(
            text.windows(3)
                .any(|line| line == ["Unspendable", "0", "sat"])
        );
        let coins = widgets::<gtk::Button>(&card)
            .into_iter()
            .find(|button| button.action_name().as_deref() == Some("win.coins"))
            .unwrap();
        let (network, filter) = coins
            .action_target_value()
            .unwrap()
            .get::<(String, String)>()
            .unwrap();
        assert_eq!((network.as_str(), filter.as_str()), ("btc", "all"));
    }

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn a_network_that_never_synced_offers_only_addresses_and_no_amounts() {
        let mut btc = network();
        btc.synced = false;
        let card = panel(&btc, None, Unit::Sat, false, None);
        let text = labels(&card);
        assert!(text.iter().any(|label| label == "Not synced"));
        assert!(!text.iter().any(|label| label.ends_with("sat")));
        let buttons = widgets::<gtk::Button>(&card);
        assert_eq!(buttons.len(), 1);
        assert_eq!(buttons[0].action_name().as_deref(), Some("win.addresses"));
        assert_eq!(buttons[0].action_target_value().unwrap().str(), Some("btc"));
    }

    // Offline setup must not direct the user to sync without a server.
    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn an_offline_unsynced_network_explains_setup_and_keeps_addresses_available() {
        let mut btc = network();
        btc.synced = false;
        let card = panel(&btc, None, Unit::Sat, true, None);
        let text = labels(&card);
        assert!(text.iter().any(|label| label == "Offline"));
        assert!(text.iter().any(|label| label == "Not synced"));
        assert!(text.iter().any(|label| label == "This network is offline. Configure a server in hw before syncing. Existing addresses are available."));
        assert!(!text.iter().any(|label| label.starts_with("Run a sync")));
        assert!(!text.iter().any(|label| label.ends_with("sat")));
        let buttons = widgets::<gtk::Button>(&card);
        assert_eq!(buttons.len(), 1);
        assert_eq!(buttons[0].action_name().as_deref(), Some("win.addresses"));
    }

    // An offline server setting does not prevent reading saved balances or listings.
    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn an_offline_synced_network_keeps_local_balances_and_all_listing_links() {
        let balances = support::balances();
        let card = panel(
            &funded_network(),
            balances.get("btc"),
            Unit::Sat,
            true,
            None,
        );
        let text = labels(&card);
        assert!(text.iter().any(|label| label == "Offline"));
        assert!(text.iter().any(|label| label == "7 000"));
        let buttons = widgets::<gtk::Button>(&card);
        for action in ["win.network", "win.coins", "win.addresses"] {
            assert!(
                buttons
                    .iter()
                    .any(|button| button.action_name().as_deref() == Some(action))
            );
        }
    }

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn each_unspendable_amount_opens_only_the_coins_it_describes() {
        let balances = support::balances();
        let card = panel(
            &funded_network(),
            balances.get("btc"),
            Unit::Sat,
            false,
            None,
        );
        let buttons = widgets::<gtk::Button>(&card);
        // Pending payments and tag locks hold 50,000 + 2,000 = 52,000 sat.
        for (caption, amount, reason) in [
            ("Unspendable", "52 000", "unspendable"),
            ("Pending payments", "50 000", "pending"),
            ("Locked by tag", "2 000", "tag"),
        ] {
            let button = buttons
                .iter()
                .find(|button| labels(*button) == [caption, amount, "sat"])
                .unwrap();
            assert_eq!(button.action_name().as_deref(), Some("win.coins"));
            let (network, filter) = button
                .action_target_value()
                .unwrap()
                .get::<(String, String)>()
                .unwrap();
            assert_eq!((network.as_str(), filter.as_str()), ("btc", reason));
        }
    }
}
