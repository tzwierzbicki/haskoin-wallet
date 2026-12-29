//! Compact ledger links for the overview and attention list.

use crate::{
    format::{Unit, network_name, unit_name},
    screens::{
        flexible, label,
        ledger::{record, tag},
        overview::icon,
        wrapped,
    },
    state::activity::{Entry, tags},
};
use adw::prelude::*;
use gtk::{
    Orientation::{Horizontal, Vertical},
    glib,
};
use hw_client::Transaction;
use std::collections::BTreeMap;

pub(super) fn recent(entry: &Entry, unit: Unit, fold: &adw::Breakpoint) -> gtk::Button {
    let tx = &entry.tx;
    let name = title(tx);
    let status = record::status(tx);
    let number = record::signed_amount(tx.amount, unit, true);
    let currency = unit_name(&entry.network, unit);

    let date = record::timestamp(tx)
        .and_then(|time| glib::DateTime::from_iso8601(time, None).ok())
        .and_then(|time| time.format("%d %b %Y").ok())
        .unwrap_or_else(|| "—".into());
    let row = gtk::Box::new(Horizontal, 10);
    let day = label(date.as_str(), "subtle");
    day.add_css_class("recent-day");
    row.append(&day);

    let description = gtk::Box::new(Horizontal, 10);
    description.add_css_class("recent-description");
    description.set_hexpand(true);
    description.append(&row_label(name, "activity-row-name"));
    fold.add_setter(&description, "orientation", Some(&Vertical.to_value()));
    fold.add_setter(&description, "spacing", Some(&3i32.to_value()));

    let context = gtk::Box::new(Horizontal, 10);
    let network = gtk::Box::new(Horizontal, 8);
    network.append(&icon(&entry.network, 17));
    let network_label = row_label(network_name(&entry.network), "recent-network");
    network_label.set_max_width_chars(20);
    network_label.set_hexpand(false);
    network.append(&network_label);
    context.append(&network);
    let caption = label(status.title, "activity-row-status");
    caption.add_css_class(status.class);
    context.append(&caption);
    description.append(&context);
    row.append(&description);

    let amount = gtk::Box::new(Horizontal, 7);
    let value = amount_label(&number, tx.amount);
    value.add_css_class("recent-number");
    amount.append(&value);
    let symbol = label(currency, "subtle");
    symbol.add_css_class("recent-unit");
    amount.append(&symbol);
    row.append(&amount);

    let value = format!("{number} {currency}");
    let button = payment_link(entry, &row, name, &value, &status);
    button.add_css_class("recent-transaction");
    button
}

pub(super) fn pending(entry: &Entry, unit: Unit) -> gtk::Button {
    let tx = &entry.tx;
    let name = title(tx);
    let status = record::status(tx);
    let value = format!(
        "{} {}",
        record::signed_amount(tx.amount, unit, true),
        unit_name(&entry.network, unit)
    );
    let text = gtk::Box::new(Vertical, 3);
    text.set_hexpand(true);
    text.append(&row_label(name, "activity-row-name"));
    let caption = wrapped(
        &format!("{}  ·  {}", entry.network.to_uppercase(), status.title),
        "activity-row-status",
    );
    caption.add_css_class(status.class);
    text.append(&caption);
    let amount = amount_label(&value, tx.amount);

    text.append(&amount);
    let row = attention_content(entry, &text);
    let button = payment_link(entry, &row, name, &value, &status);
    button.add_css_class("attention-item");
    button
}

pub(super) fn untagged(entry: &Entry, count: usize) -> gtk::Button {
    let name = network_name(&entry.network);
    let noun = if count == 1 {
        "transaction"
    } else {
        "transactions"
    };
    let detail = format!("{count} recent {noun} without tags");
    let text = gtk::Box::new(Vertical, 4);
    text.set_hexpand(true);
    text.append(&row_label(name, "activity-row-name"));
    text.append(&wrapped(&detail, "subtle"));
    let row = attention_content(entry, &text);
    let tip = format!("Show untagged transactions · {name}\n{detail}");
    let button = link(entry, &row, true, &tip, &glib::markup_escape_text(&tip));
    button.add_css_class("attention-item");
    button
}

fn attention_content(entry: &Entry, text: &gtk::Box) -> gtk::Box {
    let row = gtk::Box::new(Horizontal, 12);
    row.append(&icon(&entry.network, 18));
    row.append(text);
    let next = gtk::Image::from_icon_name("go-next-symbolic");
    next.add_css_class("attention-chevron");
    row.append(&next);
    row
}

fn row_label(text: &str, class: &str) -> gtk::Label {
    let widget = flexible(text, class);
    // The whole row has one tooltip with the complete transaction details.
    widget.set_tooltip_text(None);
    widget
}

fn amount_label(value: &str, amount: i64) -> gtk::Label {
    let text = label(value, "activity-row-amount");
    text.set_xalign(1.);
    if amount > 0 {
        text.add_css_class("gain");
    }
    text
}

fn payment_link(
    entry: &Entry,
    row: &gtk::Box,
    name: &str,
    value: &str,
    status: &record::Status,
) -> gtk::Button {
    let mut tip = format!(
        "{name} · {} · {value}\n{} · {}",
        network_name(&entry.network),
        status.title,
        status.detail,
    );
    if let Some(time) = record::timestamp(&entry.tx) {
        tip.push('\n');
        tip.push_str(time);
    }
    let mut markup = glib::markup_escape_text(&tip).to_string();
    let names: BTreeMap<_, _> = tags(&entry.tx)
        .map(|tag| (tag.name.as_str(), tag.color.as_deref()))
        .collect();
    if !names.is_empty() {
        tip.push_str("\nTags: ");
        tip.push_str(&names.keys().copied().collect::<Vec<_>>().join(", "));
        markup.push_str("\nTags: ");
        markup.push_str(
            &names
                .into_iter()
                .map(|(name, color)| tag::name(name, color))
                .collect::<Vec<_>>()
                .join(", "),
        );
    }
    link(entry, row, false, &tip, &markup)
}

fn link(entry: &Entry, row: &gtk::Box, untagged: bool, tip: &str, markup: &str) -> gtk::Button {
    let button = gtk::Button::builder()
        .css_classes(["flat", "activity-link"])
        .action_name("win.activity")
        .action_target(&entry.link(untagged).to_variant())
        .tooltip_markup(markup)
        .child(row)
        .build();
    button.update_property(&[gtk::accessible::Property::Label(tip)]);
    button
}

// Use the destination's label when the payment clearly names one destination.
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
