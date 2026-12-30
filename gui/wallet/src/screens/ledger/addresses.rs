//! Two views of already issued addresses. Both chains stay local so browsing
//! or copying an address never asks the wallet to issue another one.

mod receive;

use super::{Row, Sheet, Tab, Toolbar, balance, filters, footer, format, inspector, layout, table};
use crate::{format::Unit, state::TagLocks};
use adw::prelude::*;
use gtk::{
    Orientation::{Horizontal, Vertical},
    glib,
};
use hw_client::{Address, Network};
use std::{rc::Rc, sync::Arc};

const TYPES: [&str; 3] = ["All types", "bip44", "bip84"];

pub struct Register {
    pub edits: Rc<crate::screens::edit::Inline>,
    create: receive::Controls,
    sheet: Sheet,
    chain: adw::ToggleGroup,
    kind: gtk::DropDown,
    usage: gtk::DropDown,
    network: String,
    rows: Arc<[Address]>,
}

impl Register {
    pub fn inspect(&self, position: u32) {
        // The snapshot includes both chains, but the table shows only one.
        let index = position as usize;
        let change = self.rows[index].internal;
        self.chain.set_active(u32::from(change));
        let offset = self.rows[..index]
            .iter()
            .filter(|a| a.internal != change)
            .count();
        self.sheet.inspect(position - offset as u32);
    }

    pub fn selected(&self) -> Option<&Address> {
        let row = self
            .sheet
            .selection
            .selected_item()?
            .downcast::<glib::BoxedAnyObject>()
            .ok()?;
        Some(&self.rows[row.borrow::<Row>().index])
    }
}

pub fn view(
    holdings: &Network,
    unit: Unit,
    rows: Arc<[Address]>,
    locks: TagLocks,
    previous: Option<Register>,
) -> (gtk::Widget, Register) {
    let previous = previous
        .as_ref()
        .filter(|old| old.network == holdings.network);
    let search = gtk::SearchEntry::builder()
        .placeholder_text("Search addresses")
        .max_width_chars(17)
        .valign(gtk::Align::Center)
        .tooltip_text("Search by address, path, label or tag (Ctrl+F)")
        .build();
    let chain = adw::ToggleGroup::new();
    let change = rows.iter().filter(|a| a.internal).count();
    for (name, count) in [("Receiving", rows.len() - change), ("Change", change)] {
        chain.add(
            adw::Toggle::builder()
                .name(name)
                .label(format!("{name}   {count}"))
                .build(),
        );
    }
    let kind = gtk::DropDown::from_strings(&TYPES);
    kind.update_property(&[gtk::accessible::Property::Label("Address type")]);
    kind.set_visible(holdings.accounts.len() > 1);
    let usage = gtk::DropDown::from_strings(&["All addresses", "Used", "Unused"]);
    usage.update_property(&[gtk::accessible::Property::Label("Address usage")]);
    usage.set_visible(holdings.synced);
    if let Some(old) = previous {
        search.set_text(&old.sheet.search.text());
        chain.set_active(old.chain.active());
        if kind.is_visible() {
            kind.set_selected(old.kind.selected());
        }
        if holdings.synced {
            usage.set_selected(old.usage.selected());
        }
    }
    let toolbar = Toolbar::new(holdings, unit, Tab::Addresses, &search);
    let (bar, model, create) = filter_bar(&rows, &chain, &search, &kind, &usage);
    let selection = gtk::SingleSelection::new(Some(model.clone()));
    if let Some(old) = previous.and_then(Register::selected)
        && let Some(index) =
            (0..model.n_items()).find(|&i| rows[table::row_index(&model, i)].address == old.address)
    {
        selection.set_selected(index);
    }
    let table = columns(&rows, &selection, unit, holdings.synced, &chain);
    let currency = format::unit_name(&holdings.network, unit);
    let edits = crate::screens::edit::Inline::new(&holdings.network, locks);
    let inspector = inspector::listing(
        &selection,
        rows.clone(),
        unit,
        currency,
        &toolbar.close,
        ("Address details", "Select an address to see its details."),
        {
            let edits = edits.clone();
            move |row, amounts| inspector::address_details(row, amounts, &edits)
        },
    );
    let content = gtk::Box::new(Vertical, 0);
    content.append(&toolbar.bar);
    let figures = balance::view(holdings, unit);
    content.append(&figures);
    content.append(&bar);
    content.append(&table::register(&table, &model, Tab::Addresses));
    content.append(&footer::listing(
        &model,
        rows.clone(),
        unit,
        currency,
        ("address", "addresses"),
        holdings.synced.then_some("Balance"),
        amount,
    ));
    let old = previous.map(|old| &old.sheet);
    let show_details = !rows.is_empty() && old.is_none_or(Sheet::show_details);
    let (view, panes) = layout(&content, &figures, &inspector, show_details);
    let sheet = Sheet {
        panes,
        table,
        selection,
        search,
        focus: toolbar.close.clone().upcast(),
    };
    sheet.connect(&toolbar, old, Some(&edits));
    let register = Register {
        edits,
        sheet,
        create,
        chain,
        kind,
        usage,
        network: holdings.network.clone(),
        rows,
    };
    if let Some(previous) = previous
        && let Some((old, new)) = previous.selected().zip(register.selected())
        && old.address == new.address
    {
        register.sheet.reopen(&previous.sheet);
    }
    (view.upcast(), register)
}

pub fn path(a: &Address) -> String {
    format!("{}{}", a.account_type, a.derivation)
}

pub(super) fn status(a: &Address) -> (&'static str, &'static str) {
    match &a.balance {
        None => ("Not synced", "ledger-waiting"),
        Some(b) if b.txs == 0 => ("Unused", "ledger-unconfirmed"),
        Some(_) => ("Used", "ledger-confirmed"),
    }
}

fn amount(a: &Address) -> Option<u64> {
    a.balance.as_ref().map(|b| b.total)
}

fn search_text(a: &Address) -> String {
    let path = path(a);
    let mut fields = vec![a.address.as_str(), &a.label, &path];
    fields.extend(a.tags.iter().map(|t| t.name.as_str()));
    fields.join("\n").to_lowercase()
}

fn filter_bar(
    rows: &Arc<[Address]>,
    chain: &adw::ToggleGroup,
    search: &gtk::SearchEntry,
    kind: &gtk::DropDown,
    usage: &gtk::DropDown,
) -> (adw::WrapBox, gtk::FilterListModel, receive::Controls) {
    let filter = gtk::CustomFilter::default();
    let source = gtk::FilterListModel::new(
        Some(filters::indexed(rows, search_text)),
        Some(filter.clone()),
    );
    let all = rows.clone();
    let select = move |chain: &adw::ToggleGroup| {
        let change = chain.active() == 1;
        let rows = all.clone();
        filter.set_filter_func(move |item| {
            let row = item
                .downcast_ref::<glib::BoxedAnyObject>()
                .unwrap()
                .borrow::<Row>();
            rows[row.index].internal == change
        });
    };
    select(chain);
    chain.connect_active_notify(select);
    let (model, clear) = filters::listing(
        source,
        rows,
        search,
        [kind, usage],
        |[kind, mode], address| {
            if kind != 0 && TYPES.get(kind as usize).copied() != Some(address.account_type.as_str())
            {
                return false;
            }
            match (mode, &address.balance) {
                (0, _) => true,
                (1, Some(b)) => b.txs > 0,
                (2, Some(b)) => b.txs == 0,
                _ => false,
            }
        },
    );
    let bar = adw::WrapBox::builder()
        .child_spacing(8)
        .line_spacing(6)
        .css_classes(["ledger-filters"])
        .build();
    chain.set_hexpand(true);
    chain.set_halign(gtk::Align::Start);
    bar.append(chain);
    let options = gtk::Box::new(Horizontal, 4);
    options.append(kind);
    options.append(usage);
    options.append(&clear);
    let create = receive::Controls::new(&bar, options, chain);
    (bar, model, create)
}

fn columns(
    rows: &Arc<[Address]>,
    selection: &gtk::SingleSelection,
    unit: Unit,
    synced: bool,
    chain: &adw::ToggleGroup,
) -> gtk::ColumnView {
    use table::column;
    let table = table::new_table(selection);
    column(
        &table,
        rows,
        "Path",
        Some(115),
        "ledger-date",
        false,
        |label, a| {
            let path = path(a);
            label.set_text(&path);
            label.set_tooltip_text(Some(&path));
        },
    );
    let address = column(
        &table,
        rows,
        "Address",
        Some(157),
        "ledger-identifier",
        false,
        |label, a| {
            label.set_ellipsize(gtk::pango::EllipsizeMode::Middle);
            label.set_text(&a.address);
            label.set_tooltip_text(Some(&a.address));
        },
    );
    let label = column(
        &table,
        rows,
        "Label",
        None,
        "ledger-user-label",
        false,
        |label, a| {
            label.set_text(if a.label.is_empty() { "—" } else { &a.label });
            label.set_tooltip_text((!a.label.is_empty()).then_some(a.label.as_str()));
        },
    );
    // Give the address all remaining space on a chain without labels.
    let labelled = [false, true].map(|internal| {
        rows.iter()
            .any(|a| a.internal == internal && !a.label.is_empty())
    });
    let show_label = move |chain: &adw::ToggleGroup| {
        let show = labelled[usize::from(chain.active() == 1)];
        label.set_visible(show);
        address.set_expand(!show);
    };
    show_label(chain);
    chain.connect_active_notify(show_label);
    column(
        &table,
        rows,
        "Tags",
        Some(92),
        "ledger-tags",
        false,
        |label, a| super::tag::list(label, &a.tags),
    );
    column(
        &table,
        rows,
        "Usage",
        Some(106),
        "ledger-status",
        false,
        |label, a| {
            let (name, class) = status(a);
            label.set_text(name);
            label.set_css_classes(&["ledger-status", class]);
        },
    );
    if synced {
        column(
            &table,
            rows,
            "Transactions",
            Some(115),
            "ledger-number",
            true,
            |label, a| {
                label.set_text(
                    &a.balance
                        .as_ref()
                        .map_or_else(|| "—".into(), |b| b.txs.to_string()),
                );
            },
        );
        table::amount(&table, rows, "Balance", unit, amount);
        table::align_amount_headers(&table, 2);
    }
    table
}

#[cfg(test)]
mod tests;
