//! hw groups amounts by address. Only the payments to the same address
//! have a known relative order. Group the addresses by their role.

use super::{Amounts, field, identifier, label, order, record, section, tags, wrapped};
use crate::state::TagLocks;
use adw::prelude::*;
use gtk::Orientation::Vertical;
use hw_client::{NonstandardInput, Tag, Transaction};

pub(super) fn outputs(tx: &Transaction, amounts: Amounts<'_>, locks: &TagLocks) -> gtk::Box {
    let body = entries(tx, "Outputs by address");
    let mut group = None;
    for output in order::outputs(tx) {
        heading(&body, &mut group, output.group.heading());
        let row = section("");
        if let Some(own) = output.own {
            if output.group == order::Group::Recipients {
                row.append(&label("This portfolio", "inspector-owner"));
            }
            account(&row, &own.account_type, &own.path, &own.label);
        }
        address_entry(&row, tx, output.address, output.own.is_some(), locks);
        output_values(
            &row,
            tx.output_amounts(output.address, output.total),
            amounts,
        );
        body.append(&row);
    }
    for output in &tx.nonstandard_outputs {
        heading(&body, &mut group, "Other outputs");
        let row = section("Nonstandard output");
        if let Some(address) = &output.address {
            row.append(&identifier("Address", address));
        }
        row.append(&field("Amount", &amounts.show(output.value)));
        row.append(&identifier("Output script", &output.script));
        if let Some(spender) = &output.spender {
            row.append(&identifier("Spent by", &spender.txid));
            row.append(&field("Input index", &spender.input.to_string()));
        }
        body.append(&row);
    }
    if tx.own_outputs.is_empty() && tx.other_outputs.is_empty() && tx.nonstandard_outputs.is_empty()
    {
        body.append(&section("No output details available"));
    }
    body
}

fn output_values(row: &gtk::Box, values: &[u64], amounts: Amounts<'_>) {
    if let [value] = values {
        row.append(&field("Amount", &amounts.show(*value)));
    } else {
        row.append(&label(
            &format!("{} outputs to this address", values.len()),
            "inspector-note",
        ));
        for (index, value) in values.iter().enumerate() {
            row.append(&field(
                &format!("Payment {}", index + 1),
                &amounts.show(*value),
            ));
        }
    }
}

pub(super) fn inputs(tx: &Transaction, amounts: Amounts<'_>, locks: &TagLocks) -> gtk::Box {
    let body = entries(tx, "Inputs by address");
    let mut group = None;
    for (address, input) in order::own_inputs(tx) {
        heading(&body, &mut group, "This portfolio");
        let row = section("");
        account(&row, &input.account_type, &input.path, &input.label);
        address_entry(&row, tx, address, true, locks);
        row.append(&field("Input total", &amounts.show(input.value)));
        for coin in &input.outpoints {
            if let Some(text) = tx.input_labels.get(&coin.txid) {
                row.append(&wrapped(text, "inspector-note"));
            }
            row.append(&identifier(
                "Spent coin",
                &format!("{}:{}", coin.txid, coin.index),
            ));
        }
        body.append(&row);
    }
    for (address, value) in order::other_inputs(tx) {
        let title = if tx.other_portfolios.contains_key(address) {
            "Other portfolios"
        } else {
            "Other inputs"
        };
        heading(&body, &mut group, title);
        let row = section("");
        address_entry(&row, tx, address, false, locks);
        row.append(&field("Input total", &amounts.show(*value)));
        body.append(&row);
    }
    for input in &tx.nonstandard_inputs {
        heading(&body, &mut group, "Other inputs");
        body.append(&nonstandard_input(input, amounts));
    }
    if tx.own_inputs.is_empty() && tx.other_inputs.is_empty() && tx.nonstandard_inputs.is_empty() {
        body.append(&section("No input details available"));
    }
    body
}

fn nonstandard_input(input: &NonstandardInput, amounts: Amounts<'_>) -> gtk::Box {
    let row = section(if input.coinbase {
        "Coinbase input"
    } else {
        "Nonstandard input"
    });
    if let Some(value) = input.value {
        row.append(&field("Amount", &amounts.show(value)));
    }
    if let Some(address) = &input.address {
        row.append(&identifier("Address", address));
    }
    if !input.coinbase {
        row.append(&identifier(
            "Spent coin",
            &format!("{}:{}", input.txid, input.output),
        ));
    }
    if !input.script.is_empty() {
        row.append(&identifier("Input script", &input.script));
    }
    if let Some(script) = &input.previous_script {
        row.append(&identifier("Previous output script", script));
    }
    row
}

fn heading(body: &gtk::Box, current: &mut Option<&'static str>, title: &'static str) {
    if current.replace(title) != Some(title) {
        body.append(&wrapped(title, "inspector-group"));
    }
}

fn entries(tx: &Transaction, name: &str) -> gtk::Box {
    let list = gtk::Box::new(Vertical, 0);
    let heading = section(record::description(tx));
    heading.add_css_class("ledger-inspector-hero");
    heading.append(&label(name, "inspector-note"));
    list.append(&heading);
    list
}

fn address_entry(row: &gtk::Box, tx: &Transaction, address: &str, own: bool, locks: &TagLocks) {
    if let Some(p) = tx.other_portfolios.get(address) {
        row.append(&wrapped(&order::portfolio_name(p), "inspector-owner"));
        account(row, &p.account_type, &p.path, &p.label);
    } else if !own && !tx.contacts.contains_key(address) {
        row.append(&label("External address", "heading"));
    }
    if let Some(contact) = tx.contacts.get(address) {
        row.append(&wrapped(
            if contact.label.is_empty() {
                "Contact"
            } else {
                &contact.label
            },
            "heading",
        ));
        tag_group(row, "Contact tags", &contact.tags, None);
    }
    row.append(&identifier("Address", address));
    if let Some(list) = tx.address_tags.get(address) {
        tag_group(row, "Address tags", list, Some(locks));
    }
}

fn account(row: &gtk::Box, kind: &str, path: &str, text: &str) {
    if !text.is_empty() {
        row.append(&wrapped(text, "heading"));
    }
    let derivation = wrapped(&format!("{kind}  {path}"), "ledger-identifier");
    derivation.set_selectable(true);
    row.append(&derivation);
}

fn tag_group(row: &gtk::Box, caption: &str, list: &[Tag], locks: Option<&TagLocks>) {
    if !list.is_empty() {
        row.append(&label(caption, "inspector-note"));
        row.append(&tags(list, locks));
    }
}
