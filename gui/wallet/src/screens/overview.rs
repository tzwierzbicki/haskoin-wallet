//! Show the balances supplied by hw. An unsynced network has no known total.

use adw::prelude::*;
use gtk::Orientation::{Horizontal, Vertical};
use hw_client::{Network, Overview, Portfolio};

use super::{flexible, label, network_icon, status};
use crate::{
    format::{Unit, amount, network_name, unit_name},
    state::State,
};

fn icon(network: &str, size: i32) -> gtk::Image {
    gtk::Image::builder()
        .paintable(&network_icon(network))
        .pixel_size(size)
        .build()
}

fn open(network: &str) -> gtk::Button {
    gtk::Button::builder()
        .action_name("win.network")
        .action_target(&network.to_variant())
        .build()
}

pub fn navigation(state: &State) -> gtk::ScrolledWindow {
    let list = gtk::Box::new(Vertical, 3);
    list.add_css_class("navigation");
    list.append(&label("PORTFOLIO", "section-name"));
    let overview = gtk::Button::builder()
        .action_name("win.overview")
        .css_classes(["flat"])
        .build();
    let row = gtk::Box::new(Horizontal, 12);
    row.append(&gtk::Image::from_icon_name("view-grid-symbolic"));
    row.append(&label("Overview", "nav-label"));
    overview.set_child(Some(&row));
    if state.network().is_none() {
        overview.add_css_class("current");
    }
    list.append(&overview);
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
            if n.synced {
                let button = open(&n.network);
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

pub fn view(data: &Overview, unit: Unit) -> gtk::Widget {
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
                    row.append(&panel(network, unit));
                }
                fold.add_setter(&row, "orientation", Some(&Vertical.to_value()));
                fold.add_setter(&row, "homogeneous", Some(&false.to_value()));
                body.append(&row);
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

fn panel(n: &Network, unit: Unit) -> gtk::Box {
    let card = gtk::Box::new(Vertical, 15);
    card.add_css_class("balance-panel");
    let title = gtk::Box::new(Horizontal, 10);
    title.append(&icon(&n.network, 24));
    title.append(&flexible(network_name(&n.network), "title-3"));
    if n.synced {
        let button = open(&n.network);
        button.set_child(Some(
            &adw::ButtonContent::builder()
                .label("Transactions")
                .icon_name("go-next-symbolic")
                .build(),
        ));
        button.add_css_class("transactions");
        title.append(&button);
    }
    card.append(&title);
    if n.synced {
        let b = &n.balance;
        let total = gtk::Box::new(Horizontal, 10);
        total.append(&label(&amount(b.total, unit), "total"));
        total.append(&label(unit_name(&n.network, unit), "subtle"));
        card.append(&total);
        let fraction = if b.total == 0 {
            0.
        } else {
            b.spendable as f64 / b.total as f64
        };
        let meter = gtk::ProgressBar::builder()
            .fraction(fraction.min(1.0))
            .build();
        meter.set_tooltip_text(Some("Spendable share of the total balance"));
        card.append(&meter);
        let lines = gtk::Box::new(Vertical, 0);
        for (name, value) in [
            ("Spendable", b.spendable),
            ("Confirmed", b.confirmed),
            ("Unconfirmed", b.unconfirmed),
        ] {
            let row = gtk::Box::new(Horizontal, 12);
            row.add_css_class("balance-row");
            row.append(&flexible(name, "subtle"));
            row.append(&label(
                &amount(value, unit),
                if name == "Spendable" {
                    "spendable"
                } else {
                    "figure"
                },
            ));
            row.append(&label(unit_name(&n.network, unit), "subtle"));
            lines.append(&row);
        }
        card.append(&lines);
    } else {
        card.append(&label("Not synced", "unknown"));
        let hint = label(
            "Run a sync in hw, then refresh to see the balance and transactions.",
            "subtle",
        );
        hint.set_wrap(true);
        hint.set_max_width_chars(40);
        card.append(&hint);
    }
    let counts = gtk::Box::new(Horizontal, 20);
    counts.set_vexpand(true);
    counts.set_valign(gtk::Align::End);
    counts.append(&label(&format!("Addresses   {}", n.addresses), "subtle"));
    if n.synced {
        counts.append(&label(&format!("Coins   {}", n.balance.coins), "subtle"));
    }
    card.append(&counts);
    card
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
