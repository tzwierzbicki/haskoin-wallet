//! Explain the selected portfolio's side of a transaction. The headline
//! already gives the net amount. Each row here is one address total.

use super::order::{self, Group, Output};
use super::{Amounts, field, label, section, wrapped};
use adw::prelude::*;
use gtk::Orientation::{Horizontal, Vertical};
use hw_client::Transaction;

pub(super) fn view(
    tx: &Transaction,
    amounts: Amounts<'_>,
    tabs: &adw::ToggleGroup,
) -> Option<gtk::Box> {
    let rows = order::outputs(tx);
    let primary = rows.first()?.group;
    let title = match primary {
        Group::Received if tx.pending.is_none() && !tx.dead => "Received at",
        Group::Received => "Receiving address",
        Group::Recipients if tx.pending.is_none() && !tx.dead => "Paid to",
        Group::Recipients => "Recipients",
        Group::Destination => "Destination",
        Group::Own => "To this portfolio",
        Group::Change | Group::Other => return None,
    };
    let body = section("");
    if tx.direction == "internal" {
        source(&body, tx, tabs);
    }
    let count = rows.iter().take_while(|row| row.group == primary).count();
    let single_receipt = primary == Group::Received
        && count == 1
        && u64::try_from(tx.amount).ok() == Some(*rows[0].total);
    body.append(&wrapped(title, "inspector-key"));
    for row in rows[..count].iter().take(2) {
        let amount = (!single_receipt).then(|| amounts.show(*row.total));
        body.append(&destination(tx, row, amount));
    }
    if count > 2 {
        body.append(&more(tabs, "outputs", count - 2));
    }
    if let Some(change) = rows.iter().find(|row| row.group == Group::Change) {
        body.append(&field("Change", &amounts.show(*change.total)));
    }
    if !tx.own_inputs.is_empty() && !tx.other_inputs.is_empty() {
        body.append(&wrapped(
            "This transaction also spends funds from outside this portfolio.",
            "inspector-note",
        ));
    }
    if primary == Group::Received
        && let Some(name) = order::funding_portfolio(tx)
    {
        body.append(&field("From", &name));
    }
    Some(body)
}

fn source(body: &gtk::Box, tx: &Transaction, tabs: &adw::ToggleGroup) {
    let inputs = order::own_inputs(tx);
    if let Some((_, input)) = inputs.first() {
        let path = format!("{}{}", input.account_type, input.path);
        let name = if input.label.is_empty() {
            path
        } else {
            format!("{} · {path}", input.label)
        };
        body.append(&field("From", &name));
        if inputs.len() > 1 {
            body.append(&more(tabs, "inputs", inputs.len() - 1));
        }
    }
}

fn destination(tx: &Transaction, row: &Output<'_>, amount: Option<String>) -> gtk::Box {
    let item = gtk::Box::new(Vertical, 3);
    let (name, detail) = destination_text(tx, row);
    let line = gtk::Box::new(Horizontal, 8);
    let title = wrapped(&name, "heading");
    title.set_hexpand(true);
    title.set_valign(gtk::Align::Start);
    title.set_selectable(true);
    line.append(&title);
    if let Some(amount) = amount {
        // Give the amount its full width even when a long name wraps.
        let value = label(&amount, "inspector-value");
        value.set_valign(gtk::Align::Start);
        value.set_selectable(true);
        line.append(&value);
    }
    item.append(&line);
    if !detail.is_empty() {
        let text = wrapped(&detail, "ledger-identifier");
        text.set_selectable(true);
        item.append(&text);
    }
    item
}

fn destination_text(tx: &Transaction, row: &Output<'_>) -> (String, String) {
    let address = row.address;
    if let Some(own) = row.own {
        let path = format!("{}{}", own.account_type, own.path);
        let detail = if row.group == Group::Recipients {
            format!("This portfolio · {path}")
        } else {
            path
        };
        if own.label.is_empty() {
            return (detail, String::new());
        }
        return (own.label.clone(), detail);
    }
    if let Some(p) = tx.other_portfolios.get(address) {
        let portfolio = order::portfolio_name(p);
        let path = format!("{}{}", p.account_type, p.path);
        if p.label.is_empty() {
            return (portfolio, path);
        }
        return (p.label.clone(), format!("{portfolio} · {path}"));
    }
    let name = match tx.contacts.get(address) {
        Some(contact) if !contact.label.is_empty() => &contact.label,
        Some(_) => "Contact",
        None => "External address",
    };
    (name.to_owned(), address.to_owned())
}

fn more(tabs: &adw::ToggleGroup, tab: &'static str, count: usize) -> gtk::Button {
    let page = if tab == "inputs" { "Inputs" } else { "Outputs" };
    let button = gtk::Button::builder()
        .label(format!("View {count} more in {page}"))
        .halign(gtk::Align::Start)
        .css_classes(["flat", "inspector-more"])
        .build();
    let tabs = tabs.downgrade();
    button.connect_clicked(move |_| {
        if let Some(tabs) = tabs.upgrade() {
            tabs.set_active_name(Some(tab));
            tabs.grab_focus();
        }
    });
    button
}

#[cfg(test)]
mod tests {
    use crate::format::Unit;
    use crate::screens::ledger::view;
    use crate::test_support::{labels, ledger_rows, network, widgets};
    use adw::prelude::*;
    use std::sync::Arc;

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn pending_change_follows_the_recipient_and_stays_separate_from_the_fee() {
        let mut rows = ledger_rows();
        let payment = &mut Arc::make_mut(&mut rows)[0];
        payment.own_outputs.values_mut().next().unwrap().change = Some(true);
        let (_page, register) = view(&network(), Unit::Sat, rows, None);
        let inspector = register.inspector_tabs.parent().unwrap();
        widgets::<gtk::Expander>(&inspector)[0].set_expanded(true);
        let text = labels(&inspector);
        // 50,000 sat spent = 40,000 paid + 9,000 change + 1,000 fee.
        assert!(text.windows(8).any(|line| line
            == [
                "Recipients",
                "Repair Workshop",
                "40 000 sat",
                "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU",
                "Change",
                "9 000 sat",
                "Transaction fee",
                "1 000 sat"
            ]));
        assert!(
            text.windows(2)
                .any(|line| line == ["Change added to fee", "28 sat"])
        );
    }
}
