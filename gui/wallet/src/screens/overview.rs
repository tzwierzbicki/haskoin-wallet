//! Show the balances supplied by hw. An unsynced network has no known total.

mod activity;
mod balances;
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

pub use activity::Attention;
pub use monthly::Charts;

fn breakpoint() -> adw::Breakpoint {
    adw::Breakpoint::new(adw::BreakpointCondition::parse("max-width: 970sp").unwrap())
}

pub fn view(
    data: &Overview,
    balances: &BTreeMap<String, CoinBalance>,
    activity: Result<&Activity, &String>,
    charts: &Charts,
    attention: &std::rc::Rc<Attention>,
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
    heading.add_css_class("overview-heading");
    heading.append(&label("Portfolio overview", "title-1"));
    if let Some(p) = active.filter(|p| !p.description.is_empty()) {
        let caption = flexible(&p.description, "subtle");
        caption.set_xalign(1.);
        heading.append(&caption);
    }
    body.append(&heading);
    let fold = breakpoint();
    match active {
        Some(p) if !p.networks.is_empty() => {
            let table = balances::view(&p.networks, &data.offline_networks, balances, unit, &fold);
            // Large amounts can need more room than the usual breakpoint.
            let minimum = table.measure(Horizontal, -1).0;
            fold.set_condition(Some(&adw::BreakpointCondition::new_or(
                fold.condition().unwrap(),
                adw::BreakpointCondition::parse(&format!("max-width: {minimum}px")).unwrap(),
            )));
            body.append(&table);
            if p.networks.iter().any(|n| n.synced) {
                match activity {
                    Ok(data) => body.append(&activity::view(data, unit, &fold, attention)),
                    Err(reason) => body.append(&wrapped(
                        &format!("Activity unavailable. {reason} Select Refresh to try again."),
                        "notice",
                    )),
                }
                body.append(&charts.panel);
            }
        }
        Some(_) => body.append(&label(
            "No networks are visible for this portfolio.",
            "notice",
        )),
        None => body.append(&label(
            "Choose a portfolio below. The selection in your terminal stays the same.",
            "notice",
        )),
    }
    if data.portfolios.len() > 1 || active.is_none() {
        body.append(&directory(&data.portfolios, false));
    }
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

pub fn chooser(portfolios: &[Portfolio]) -> Option<gtk::Widget> {
    let active = portfolios.iter().find(|p| p.active);
    if portfolios.len() < 2 && (active.is_some() || portfolios.is_empty()) {
        return active.map(|p| super::identity(p).upcast());
    }
    let content = gtk::Box::new(Horizontal, 6);
    if let Some(p) = active {
        content.append(&super::identity(p));
    } else {
        content.append(&label("Choose portfolio", "heading"));
    }
    content.append(&gtk::Image::from_icon_name("pan-down-symbolic"));
    let scroll = gtk::ScrolledWindow::builder()
        .hscrollbar_policy(gtk::PolicyType::Never)
        .width_request(348)
        .max_content_height(320)
        .propagate_natural_height(true)
        .child(&directory(portfolios, true))
        .build();
    let popover = gtk::Popover::builder().child(&scroll).build();
    let chooser = gtk::MenuButton::builder()
        .child(&content)
        .popover(&popover)
        .tooltip_text("Choose a portfolio for this app")
        .css_classes(["flat", "portfolio-chooser"])
        .build();
    chooser.update_property(&[gtk::accessible::Property::Label("Choose portfolio")]);
    Some(chooser.upcast())
}

fn directory(portfolios: &[Portfolio], compact: bool) -> gtk::Box {
    let list = gtk::Box::new(Vertical, 0);
    list.append(&label("Portfolios", "list-title"));
    for p in portfolios {
        let row = gtk::Box::new(Horizontal, 12);
        row.add_css_class("portfolio-row");
        row.append(&gtk::Image::from_icon_name("folder-symbolic"));
        let text = gtk::Box::new(Vertical, 2);
        let identity = format!("wallet{}  ·  portfolio{}", p.wallet, p.portfolio);
        let title = if p.name == format!("portfolio{}", p.portfolio) {
            identity
        } else {
            format!("{}  ·  {identity}", p.name)
        };
        text.append(&flexible(&title, "heading"));
        if !p.description.is_empty() {
            text.append(&flexible(&p.description, "subtle"));
        }
        row.append(&text);
        if p.active {
            if compact {
                let check = gtk::Image::from_icon_name("object-select-symbolic");
                check.set_tooltip_text(Some("Selected"));
                check.add_css_class("accent");
                row.append(&check);
            } else {
                let badge = label("Selected", "active-badge");
                badge.set_valign(gtk::Align::Center);
                row.append(&badge);
            }
            list.append(&row);
        } else {
            row.append(&gtk::Image::from_icon_name("go-next-symbolic"));
            let button = gtk::Button::builder()
                .action_name("win.select-portfolio")
                .action_target(&(p.fingerprint, p.portfolio).to_variant())
                .css_classes(["flat", "portfolio-choice"])
                .child(&row)
                .build();
            button.connect_clicked(|button| {
                if let Some(menu) = button
                    .ancestor(gtk::Popover::static_type())
                    .and_downcast::<gtk::Popover>()
                {
                    menu.popdown();
                }
            });
            list.append(&button);
        }
    }
    list
}
