//! Keep database-wide usage separate from the active portfolio's activity.

use super::{Details, field, identifier, section, tag_section, wrapped};
use crate::{format::network_name, screens::edit::Inline};
use adw::prelude::*;
use gtk::Orientation::Vertical;
use hw_client::{ContactEntry, Portfolio, Record, TagUsage};
use std::rc::Rc;

pub fn contact(c: &ContactEntry, portfolio: Option<&Portfolio>, edits: &Rc<Inline>) -> Details {
    let body = gtk::Box::new(Vertical, 0);
    let hero = section("");
    hero.add_css_class("ledger-inspector-hero");
    let title = if c.label.is_empty() {
        wrapped("Add label", "inspector-note")
    } else {
        wrapped(&c.label, "ledger-inspector-description")
    };
    let (heading, chips) = edits.fields(
        Record::Contact {
            network: c.network.clone(),
            address: c.address.clone(),
        },
        &title,
        Some(&c.label),
        &c.tags,
    );
    hero.append(&heading);
    body.append(&hero);
    body.append(&tag_section(&chips));
    let info = section("");
    info.append(&identifier("Address", &c.address));
    info.append(&field("Network", network_name(&c.network)));
    info.append(&field(
        "Created (UTC)",
        &c.created.trim_end_matches('Z').replace('T', " "),
    ));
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
        edit: Some(("Delete contact", "delete-contact")),
    }
}

pub fn tag(t: &TagUsage, portfolio: Option<&Portfolio>, edits: &Rc<Inline>) -> Details {
    let body = gtk::Box::new(Vertical, 0);
    let hero = section("");
    hero.add_css_class("ledger-inspector-hero");
    let name = super::super::tag::name_row("ledger-inspector-description", None);
    super::super::tag::bind_name(&name, t, true);
    let (heading, settings) = edits.tag_settings(&name, t);
    hero.append(&heading);
    hero.append(&settings);
    body.append(&hero);
    let usage = section("All wallets and portfolios");
    usage.append(&field("Addresses", &t.addresses.to_string()));
    usage.append(&field("Contacts", &t.contacts.to_string()));
    usage.append(&field("Transactions", &t.txs.to_string()));
    body.append(&usage);
    body.append(&activity(portfolio, None, "win.tag-activity", &t.name));
    Details {
        body,
        edit: Some(("Delete tag", "delete-tag")),
    }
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
