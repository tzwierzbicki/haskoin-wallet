//! Links from the active portfolio to the full ledger on each network.

use super::{Unit, flexible, icon, label, network_name, unit_name};
use crate::{
    screens::ledger::record,
    state::activity::{Activity, Entry, tags},
};
use adw::prelude::*;
use gtk::Orientation::{Horizontal, Vertical};
use hw_client::Transaction;

pub(super) fn view(
    activity: &Activity,
    unit: Unit,
    fold: &adw::Breakpoint,
    chart: Option<gtk::Box>,
) -> gtk::Box {
    let area = gtk::Box::new(Horizontal, 0);
    area.add_css_class("overview-activity");
    let queue = section("Needs attention");
    queue.set_width_request(352);
    queue.set_hexpand(false);
    queue.add_css_class("attention");
    let recent = section("Recent transactions");
    recent.set_hexpand(true);
    fold.add_setter(&area, "orientation", Some(&Vertical.to_value()));
    let body = gtk::Box::new(Vertical, 0);
    body.append(&area);
    if let Some(chart) = chart {
        area.append(&chart);
        area.append(&queue);
        recent.add_css_class("overview-activity");
        body.append(&recent);
    } else {
        area.append(&queue);
        area.append(&recent);
    }

    for entry in &activity.pending {
        queue.append(&payment(entry, unit));
    }
    // Count only the rows visible here. A full history read just to get
    // an untagged count would make opening the overview expensive.
    let mut groups: Vec<(&Entry, usize)> = Vec::new();
    for entry in &activity.recent {
        recent.append(&payment(entry, unit));
        if tags(&entry.tx).next().is_none() {
            if let Some((_, count)) = groups.iter_mut().find(|(e, _)| e.network == entry.network) {
                *count += 1;
            } else {
                groups.push((entry, 1));
            }
        }
    }
    if activity.pending.is_empty() && groups.is_empty() {
        queue.append(&empty("No outstanding items"));
    }
    if activity.recent.is_empty() {
        recent.append(&empty("No recent transactions"));
    }
    for (entry, count) in groups {
        let noun = if count == 1 {
            "transaction"
        } else {
            "transactions"
        };
        let row = gtk::Box::new(Horizontal, 10);
        row.append(&icon(&entry.network, 18));
        row.append(&description(
            &format!("{count} recent {noun} without tags"),
            &format!("{}  ·  View untagged", entry.network.to_uppercase()),
            "subtle",
        ));
        let button = link(entry, &row, true);
        button.set_tooltip_text(Some(&format!(
            "Show untagged transactions · {}",
            network_name(&entry.network)
        )));
        queue.append(&button);
    }
    body
}

fn section(name: &str) -> gtk::Box {
    let section = gtk::Box::new(Vertical, 0);
    section.append(&label(name, "list-title"));
    section
}

fn empty(text: &str) -> gtk::Label {
    let caption = label(text, "subtle");
    caption.add_css_class("activity-empty");
    caption
}

fn link(entry: &Entry, row: &gtk::Box, untagged: bool) -> gtk::Button {
    row.append(&gtk::Image::from_icon_name("go-next-symbolic"));
    gtk::Button::builder()
        .css_classes(["flat", "activity-row"])
        .action_name("win.activity")
        .action_target(&entry.link(untagged).to_variant())
        .child(row)
        .build()
}

fn description(name: &str, detail: &str, class: &str) -> gtk::Box {
    let text = gtk::Box::new(Vertical, 2);
    text.append(&flexible(name, "activity-name"));
    let caption = label(detail, class);
    caption.add_css_class("activity-detail");
    text.append(&caption);
    text
}

fn payment(entry: &Entry, unit: Unit) -> gtk::Button {
    let tx = &entry.tx;
    let network = &entry.network;
    let status = record::status(tx);
    let name = title(tx);
    let value = format!(
        "{} {}",
        record::signed_amount(tx.amount, unit, true),
        unit_name(network, unit)
    );
    let row = gtk::Box::new(Horizontal, 10);
    row.append(&icon(network, 18));
    let code = network.to_uppercase();
    let time = record::timestamp(tx);
    let pending = tx.pending.is_some();
    if pending {
        row.append(&description(
            name,
            &format!("{code}  ·  {}", status.title),
            status.class,
        ));
    } else {
        let date = time.and_then(|t| t.split_once('T')).map_or("—", |(d, _)| d);
        row.append(&description(name, &format!("{code}  ·  {date}"), "subtle"));
        let badge = label(status.title, status.class);
        badge.add_css_class("ledger-status");
        badge.set_valign(gtk::Align::Center);
        row.append(&badge);
    }
    let amount = label(&value, "activity-amount");
    amount.set_xalign(1.);
    if !pending {
        amount.set_width_chars(16);
    }
    if tx.amount > 0 {
        amount.add_css_class("gain");
    }
    row.append(&amount);
    let button = link(entry, &row, false);
    let tip = [
        network_name(network),
        name,
        &value,
        &status.detail,
        time.unwrap_or(""),
    ];
    button.set_tooltip_text(Some(
        &tip.into_iter()
            .filter(|s| !s.is_empty())
            .collect::<Vec<_>>()
            .join(" · "),
    ));
    button
}

// A labelled destination is more useful than six identical "Incoming
// transaction" rows. Never imply that one of several recipients got it all.
fn title(tx: &Transaction) -> &str {
    if tx.label.is_empty() {
        let name = match tx.direction.as_str() {
            "incoming" if tx.own_outputs.len() == 1 => {
                tx.own_outputs.values().next().map(|o| &o.label)
            }
            "outgoing"
                if tx.other_outputs.len() == 1
                    && tx.nonstandard_outputs.is_empty()
                    && tx.own_outputs.values().all(|o| o.change == Some(true)) =>
            {
                tx.other_outputs
                    .keys()
                    .next()
                    .and_then(|a| tx.contacts.get(a))
                    .map(|c| &c.label)
            }
            _ => None,
        };
        if let Some(name) = name.filter(|s| !s.is_empty()) {
            return name;
        }
    }
    record::description(tx)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::state::activity::Link;
    use crate::test_support::{labels, ledger_rows, widgets};

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn a_bitcoin_cash_receipt_opens_its_own_network_and_shows_the_amount_in_bch() {
        let rows = ledger_rows();
        let entry = Entry {
            network: "bch".into(),
            tx: rows[3].clone(),
        };
        let button = payment(&entry, Unit::Coin);
        // 50,000 sat is 0.00050000 BCH.
        assert!(labels(&button).iter().any(|text| text == "+0.00050000 bch"));
        assert_eq!(button.action_name().as_deref(), Some("win.activity"));
        let target = button.action_target_value().unwrap().get::<Link>().unwrap();
        assert_eq!(target.network, "bch");
        assert_eq!(target.resolve(&rows).unwrap().position, 3);
    }

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn a_conflicted_draft_links_to_details_without_offering_to_send_or_sign() {
        let rows = ledger_rows();
        let entry = Entry {
            network: "btc".into(),
            tx: rows[0].clone(),
        };
        let button = payment(&entry, Unit::Sat);
        assert_eq!(
            labels(&button),
            ["Draft replacement", "BTC  ·  Conflicted", "−41 000 sat"]
        );
        assert_eq!(button.action_name().as_deref(), Some("win.activity"));
        let target = button.action_target_value().unwrap().get::<Link>().unwrap();
        assert_eq!(target.resolve(&rows).unwrap().position, 0);
    }

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn empty_activity_has_no_links() {
        crate::test_support::init();
        let fold =
            adw::Breakpoint::new(adw::BreakpointCondition::parse("max-width: 840sp").unwrap());
        let area = view(&Activity::default(), Unit::Sat, &fold, None);
        assert!(widgets::<gtk::Button>(&area).is_empty());
        assert_eq!(
            labels(&area),
            [
                "Needs attention",
                "No outstanding items",
                "Recent transactions",
                "No recent transactions"
            ]
        );
    }
}
