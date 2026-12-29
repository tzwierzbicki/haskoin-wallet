//! Keep database-wide usage separate from the active portfolio's activity.

use super::{Details, field, identifier, section, tags, wrapped};
use crate::format::network_name;
use adw::prelude::*;
use gtk::Orientation::Vertical;
use hw_client::{ContactEntry, Portfolio, TagUsage};

pub fn contact(c: &ContactEntry, portfolio: Option<&Portfolio>) -> Details {
    let body = gtk::Box::new(Vertical, 0);
    let hero = section("");
    hero.add_css_class("ledger-inspector-hero");
    if !c.label.is_empty() {
        hero.append(&wrapped(&c.label, "ledger-inspector-description"));
    }
    hero.append(&identifier("Address", &c.address));
    body.append(&hero);
    let info = section("");
    info.append(&field("Network", network_name(&c.network)));
    info.append(&field(
        "Created (UTC)",
        &c.created.trim_end_matches('Z').replace('T', " "),
    ));
    if !c.tags.is_empty() {
        info.append(&tags(&c.tags));
    }
    body.append(&info);
    if let Some(holder) = &c.own_address {
        let own = section("Held by a wallet");
        own.append(&field("Wallet", &format!("wallet{}", holder.wallet)));
        own.append(&field(
            "Portfolio",
            &format!("portfolio{}", holder.portfolio),
        ));
        own.append(&field(
            "Path",
            &format!("{}{}", holder.account_type, holder.path),
        ));
        body.append(&own);
    }
    body.append(&activity(
        portfolio,
        Some(&c.network),
        "win.contact-activity",
        &c.address,
    ));
    Details {
        body,
        edits: vec![("Delete contact", "delete-contact")],
    }
}

pub fn tag(t: &TagUsage, portfolio: Option<&Portfolio>) -> Details {
    let body = gtk::Box::new(Vertical, 0);
    let hero = section("");
    hero.add_css_class("ledger-inspector-hero");
    let name = gtk::Box::new(gtk::Orientation::Horizontal, 8);
    if let Some(dot) = super::super::tag::dot(t.color.as_deref()) {
        name.append(&dot);
    }
    name.append(&wrapped(&t.name, "ledger-inspector-description"));
    hero.append(&name);
    hero.append(&field("Colour", t.color.as_deref().unwrap_or("None")));
    hero.append(&field(
        "Locks coins",
        if t.locks_coins { "Yes" } else { "No" },
    ));
    body.append(&hero);
    let usage = section("All wallets and portfolios");
    usage.append(&field("Addresses", &t.addresses.to_string()));
    usage.append(&field("Contacts", &t.contacts.to_string()));
    usage.append(&field("Transactions", &t.txs.to_string()));
    body.append(&usage);
    body.append(&activity(portfolio, None, "win.tag-activity", &t.name));
    let lock = if t.locks_coins {
        ("Unlock coins", "unlock-tag")
    } else {
        ("Lock coins", "lock-tag")
    };
    let edits = vec![
        ("Rename tag", "rename-tag"),
        ("Set colour", "color-tag"),
        lock,
        ("Delete tag", "delete-tag"),
    ];
    Details { body, edits }
}

fn activity(
    portfolio: Option<&Portfolio>,
    network: Option<&str>,
    action: &str,
    key: &str,
) -> gtk::Box {
    let links = section("Matching activity");
    let Some(p) = portfolio else {
        links.append(&wrapped("No active portfolio.", "inspector-note"));
        return links;
    };
    links.append(&wrapped(
        &format!("wallet{}  ·  {}", p.wallet, p.name),
        "ledger-muted",
    ));
    let mut available = false;
    for n in p
        .networks
        .iter()
        .filter(|n| n.synced && network.is_none_or(|net| net == n.network))
    {
        let button = gtk::Button::builder()
            .label(format!("View {} transactions", network_name(&n.network)))
            .action_target(&(n.network.as_str(), key).to_variant())
            .action_name(action)
            .css_classes(["transactions"])
            .build();
        links.append(&button);
        available = true;
    }
    if !available {
        links.append(&wrapped(
            "No synced network available for this selection.",
            "inspector-note",
        ));
    }
    links
}
