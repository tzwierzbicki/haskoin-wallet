//! Monthly statement figures. Switching networks changes the chart only.

mod figures;
mod plot;

use super::{Unit, label, network_name, unit_name};
use crate::{
    screens::{ledger::record::signed_amount, wrapped},
    state::monthly::Figures,
};
use adw::prelude::*;
use gtk::Orientation::{Horizontal, Vertical};
use hw_client::{Month, Network, Summary};
use std::{cell::RefCell, collections::BTreeMap, rc::Rc};

use plot::history;

/// Fill just the chart and balance lines when the slow read completes.
/// Replacing the page would discard the scroll position and keyboard focus.
pub struct Charts {
    pub(super) unit: Unit,
    selected: Rc<RefCell<String>>,
    pub(super) panel: adw::Bin,
    histories: Vec<(Network, adw::Bin)>,
}

impl Charts {
    pub fn new(unit: Unit, selected: Rc<RefCell<String>>) -> Self {
        let panel = adw::Bin::new();
        panel.set_hexpand(true);
        panel.add_css_class("monthly");
        panel.set_child(Some(&label("Reading monthly activity…", "list-title")));
        Self {
            unit,
            selected,
            panel,
            histories: Vec::new(),
        }
    }

    pub(super) fn history(&mut self, network: &Network) -> adw::Bin {
        let slot = adw::Bin::new();
        slot.set_hexpand(true);
        slot.set_halign(gtk::Align::End);
        self.histories.push((network.clone(), slot.clone()));
        slot
    }

    pub fn show(&self, result: &Figures) {
        let data = match result {
            Ok(data) => data,
            Err(reason) => {
                let warning = label(
                    &format!("Monthly activity unavailable. {reason} Select Refresh to try again."),
                    "notice",
                );
                warning.set_wrap(true);
                self.panel.set_child(Some(&warning));
                return;
            }
        };
        for (network, slot) in &self.histories {
            if let Some(summary) = data
                .get(&network.network)
                .filter(|s| !s.balances.is_empty())
            {
                slot.set_child(Some(&history(summary)));
            }
        }
        let networks = self.histories.iter().map(|(network, _)| network);
        if let Some(chart) = view(networks, data, self.unit, &self.selected) {
            self.panel.set_child(Some(&chart));
        } else {
            self.panel
                .set_child(Some(&label("No transactions", "list-title")));
        }
    }
}

fn month_name(month: &Month) -> &'static str {
    const MONTHS: [&str; 13] = [
        "—", "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec",
    ];
    MONTHS.get(usize::from(month.month)).copied().unwrap_or("—")
}

fn view<'a>(
    networks: impl IntoIterator<Item = &'a Network>,
    data: &BTreeMap<String, Summary>,
    unit: Unit,
    selected: &Rc<RefCell<String>>,
) -> Option<gtk::Box> {
    let networks: Vec<_> = networks
        .into_iter()
        .filter(|n| n.synced)
        .map(|n| n.network.as_str())
        .collect();
    let first = networks.iter().position(|name| data.contains_key(*name))?;
    let index = networks
        .iter()
        .position(|name| *name == selected.borrow().as_str())
        .unwrap_or(first);
    let panel = gtk::Box::new(Vertical, 0);
    panel.set_hexpand(true);
    let header = gtk::Box::new(Horizontal, 12);
    header.add_css_class("monthly-header");
    let title = label("Monthly activity", "heading");
    title.set_hexpand(true);
    header.append(&title);
    let pages = gtk::Stack::new();
    for name in &networks {
        if let Some(summary) = data.get(*name) {
            pages.add_named(&page(name, summary, unit), Some(name));
        } else {
            pages.add_named(&label("No transactions", "monthly-page"), Some(name));
        }
    }
    pages.set_visible_child_name(networks[index]);
    header.append(&selector(&networks, index, &pages));
    let selected = selected.clone();
    pages.connect_visible_child_name_notify(move |pages| {
        if let Some(name) = pages.visible_child_name() {
            selected.replace(name.to_string());
        }
    });
    panel.append(&header);
    panel.append(&pages);
    Some(panel)
}

fn selector(networks: &[&str], index: usize, pages: &gtk::Stack) -> gtk::Widget {
    let names: Vec<_> = networks.iter().map(|n| n.to_uppercase()).collect();
    if networks.len() == 1 {
        return label(&names[0], "subtle").upcast();
    }
    if networks.len() == 2 {
        let choice = adw::ToggleGroup::new();
        for (name, caption) in networks.iter().zip(names) {
            choice.add(adw::Toggle::builder().name(*name).label(caption).build());
        }
        choice.set_active(index as u32);
        choice
            .bind_property("active-name", pages, "visible-child-name")
            .sync_create()
            .build();
        return choice.upcast();
    }
    // Even a test wallet with every network visible fits in the compact layout.
    let choices =
        gtk::DropDown::from_strings(&names.iter().map(String::as_str).collect::<Vec<_>>());
    choices.set_selected(index as u32);
    let pages = pages.clone();
    choices.connect_selected_notify(move |choice| {
        if let Some(page) = pages
            .pages()
            .item(choice.selected())
            .and_downcast::<gtk::StackPage>()
        {
            pages.set_visible_child(&page.child());
        }
    });
    choices.upcast()
}

fn page(network: &str, summary: &Summary, unit: Unit) -> gtk::Box {
    let months = &summary.months;
    let page = gtk::Box::new(Vertical, 8);
    page.add_css_class("monthly-page");
    let key = gtk::Box::new(Horizontal, 8);
    let currency = label(
        &format!("Confirmed · {}", unit_name(network, unit)),
        "heading",
    );
    currency.set_margin_end(10);
    key.append(&currency);
    for (class, text) in [("bar-in", "Incoming"), ("bar-out", "Outgoing")] {
        let swatch = gtk::Box::new(Horizontal, 0);
        swatch.set_css_classes(&["monthly-key", class]);
        swatch.set_valign(gtk::Align::Center);
        key.append(&swatch);
        key.append(&label(text, "subtle"));
    }
    let button = gtk::Button::builder()
        .hexpand(true)
        .halign(gtk::Align::End)
        .label("View figures")
        .css_classes(["flat", "accent"])
        .build();
    let title = format!(
        "Monthly activity · {} ({})",
        network_name(network),
        unit_name(network, unit)
    );
    let rows = months.clone();
    let note = coverage(summary, network, unit);
    page.append(&key);
    page.append(&plot::bars(months, network, unit));
    page.append(&wrapped(&note, "subtle"));
    button.connect_clicked(move |button| {
        figures::dialog(&title, &rows, unit, &note).present(Some(button));
    });
    key.append(&button);
    if months.iter().any(|m| m.figures.is_none()) {
        page.append(&label("—  History unavailable", "subtle"));
    }
    page
}

fn coverage(summary: &Summary, network: &str, unit: Unit) -> String {
    let mut note = if summary.months.iter().any(|m| m.partial) {
        format!("* Partial month through {}", summary.through)
    } else {
        format!("Confirmed through {}", summary.through)
    };
    let excluded = &summary.unconfirmed;
    if excluded.count != 0 {
        let count = excluded.count;
        let amount = signed_amount(excluded.amount, unit, true);
        let currency = unit_name(network, unit);
        let noun = if count == 1 {
            "transaction"
        } else {
            "transactions"
        };
        note.push_str(&format!(
            " · Excludes {count} unconfirmed {noun} ({amount} {currency})"
        ));
    }
    note
}

#[cfg(test)]
mod tests;
