//! hw groups amounts by address. Only the payments to the same address
//! have a known relative order. No address is classified as change here.

use super::{Amounts, field, identifier, label, record, section, tags, wrapped};
use adw::prelude::*;
use gtk::Orientation::Vertical;
use hw_client::{NonstandardInput, Tag, Transaction};

pub(super) fn outputs(tx: &Transaction, amounts: Amounts<'_>) -> gtk::Box {
    let body = entries(tx, "Outputs by address");
    for (address, value) in &tx.other_outputs {
        let row = address_entry(tx, address, None);
        output_values(&row, tx.output_amounts(address, value), amounts);
        body.append(&row);
    }
    for (address, output) in &tx.own_outputs {
        let row = address_entry(
            tx,
            address,
            Some((&output.account_type, &output.path, &output.label)),
        );
        output_values(&row, tx.output_amounts(address, &output.value), amounts);
        body.append(&row);
    }
    for output in &tx.nonstandard_outputs {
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

pub(super) fn inputs(tx: &Transaction, amounts: Amounts<'_>) -> gtk::Box {
    let body = entries(tx, "Inputs by address");
    for (address, input) in &tx.own_inputs {
        let row = address_entry(
            tx,
            address,
            Some((&input.account_type, &input.path, &input.label)),
        );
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
    for (address, value) in &tx.other_inputs {
        let row = address_entry(tx, address, None);
        row.append(&field("Input total", &amounts.show(*value)));
        body.append(&row);
    }
    for input in &tx.nonstandard_inputs {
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

fn entries(tx: &Transaction, name: &str) -> gtk::Box {
    let list = gtk::Box::new(Vertical, 0);
    let heading = section(record::description(tx));
    heading.add_css_class("ledger-inspector-hero");
    heading.append(&label(name, "inspector-note"));
    list.append(&heading);
    list
}

fn address_entry(tx: &Transaction, address: &str, own: Option<(&str, &str, &str)>) -> gtk::Box {
    let row = section("");
    if let Some((kind, path, text)) = own {
        account(&row, "This portfolio", kind, path, text);
    } else if let Some(p) = tx.other_portfolios.get(address) {
        let name = format!("wallet{} · portfolio{}", p.wallet, p.portfolio);
        account(&row, &name, &p.account_type, &p.path, &p.label);
    } else if !tx.contacts.contains_key(address) {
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
        tag_group(&row, "Contact tags", &contact.tags);
    }
    row.append(&identifier("Address", address));
    if let Some(list) = tx.address_tags.get(address) {
        tag_group(&row, "Address tags", list);
    }
    row
}

fn account(row: &gtk::Box, owner: &str, kind: &str, path: &str, text: &str) {
    row.append(&wrapped(owner, "inspector-owner"));
    if !text.is_empty() {
        row.append(&wrapped(text, "heading"));
    }
    let derivation = wrapped(&format!("{kind}  {path}"), "ledger-identifier");
    derivation.set_selectable(true);
    row.append(&derivation);
}

fn tag_group(row: &gtk::Box, caption: &str, list: &[Tag]) {
    if !list.is_empty() {
        row.append(&label(caption, "inspector-note"));
        row.append(&tags(list));
    }
}
