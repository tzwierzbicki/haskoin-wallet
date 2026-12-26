//! Network transaction history with a searchable register and record inspector.

mod filters;
mod footer;
mod inspector;
mod record;
mod table;
#[cfg(test)]
mod tests;
mod totals;

use std::rc::Rc;

use adw::prelude::*;
use gtk::glib;
use hw_client::Transaction;

use super::label;
use crate::format::{self, Unit};

use filters::Controls;

/// Retain the query and the selected record across a refresh or unit change.
/// Positions alone are unstable as new entries can appear above the selection.
pub struct Register {
    filters: Rc<Controls>,
    inspector_tabs: adw::ToggleGroup,
    network: String,
    selection: gtk::SingleSelection,
    rows: Rc<[Transaction]>,
}

fn identity(tx: &Transaction) -> Option<&str> {
    tx.pending
        .as_ref()
        .map(|p| p.nosighash.as_str())
        .or(tx.txid.as_deref())
}

impl Register {
    fn selected_id(&self) -> Option<&str> {
        let item = self
            .selection
            .selected_item()?
            .downcast::<glib::BoxedAnyObject>()
            .ok()?;
        identity(&self.rows[item.borrow::<Row>().index])
    }
}

/// Build a register for the rows returned by the wallet in their supplied order.
pub fn view(
    network: &str,
    unit: Unit,
    rows: Rc<[Transaction]>,
    previous: Option<Register>,
) -> (gtk::Widget, Register) {
    let previous = previous.filter(|old| old.network == network);
    let unit_name = format::unit_name(network, unit);
    let filters = Controls::new(&rows, previous.as_ref().map(|old| old.filters.as_ref()));
    let search = filters.search.clone();
    let model = filters.model(&rows);
    let selection = select(&model, &rows, previous.as_ref());
    let table = table::columns(&rows, &selection, unit);
    let close = gtk::Button::builder()
        .icon_name("window-close-symbolic")
        .tooltip_text("Close transaction details")
        .css_classes(["flat", "circular"])
        .valign(gtk::Align::Center)
        .build();
    close.update_property(&[gtk::accessible::Property::Label(
        "Close transaction details",
    )]);
    let inspector_tabs = inspector::tabs(previous.as_ref().map(|old| &old.inspector_tabs));
    let inspector = inspector::view(
        &selection,
        rows.clone(),
        unit,
        unit_name,
        &close,
        &inspector_tabs,
    );

    let details = gtk::Button::builder()
        .label("Details")
        .tooltip_text("Show the selected transaction")
        .css_classes(["ledger-details-button"])
        .valign(gtk::Align::Center)
        .build();
    let content = gtk::Box::new(gtk::Orientation::Vertical, 0);
    content.append(&toolbar(network, unit_name, &details, &search));
    content.append(&filters.bar());
    content.append(&table::register(&table, &model, rows.is_empty()));
    content.append(&footer::view(&model, &rows, unit, unit_name));
    let panes = adw::OverlaySplitView::builder()
        .content(&content)
        .sidebar(&inspector)
        .sidebar_position(gtk::PackType::End)
        .min_sidebar_width(340.0)
        .max_sidebar_width(340.0)
        .show_sidebar(!rows.is_empty())
        .build();
    connect_inspector(&panes, &selection, &table, &details, &close);

    let view = adw::BreakpointBin::builder()
        .child(&panes)
        .hexpand(true)
        .vexpand(true)
        .width_request(470)
        .height_request(180)
        .css_classes(["transaction-ledger"])
        .build();
    let fold = adw::Breakpoint::new(adw::BreakpointCondition::parse("max-width: 990sp").unwrap());
    fold.add_setter(&panes, "collapsed", Some(&true.to_value()));
    fold.add_setter(&panes, "show-sidebar", Some(&false.to_value()));
    view.add_breakpoint(fold);

    let register = Register {
        filters,
        inspector_tabs,
        selection,
        network: network.into(),
        rows,
    };
    let shortcuts = gtk::ShortcutController::new();
    shortcuts.set_scope(gtk::ShortcutScope::Managed);
    shortcuts.add_shortcut(gtk::Shortcut::new(
        gtk::ShortcutTrigger::parse_string("<Control>f"),
        Some(gtk::CallbackAction::new(move |_, _| {
            search.grab_focus().into()
        })),
    ));
    view.add_controller(shortcuts);
    (view.upcast(), register)
}

/// Keep search text beside each source index. FilterListModel retains order and
/// lets the selection follow the same item if the current query still matches.
struct Row {
    index: usize,
    search: String,
}

fn toolbar(
    network: &str,
    unit_name: &str,
    details: &gtk::Button,
    search: &gtk::SearchEntry,
) -> gtk::Box {
    let bar = gtk::Box::new(gtk::Orientation::Horizontal, 10);
    bar.add_css_class("ledger-toolbar");

    let title_text = format!("{} transactions", format::network_name(network));
    let title = label(&title_text, "ledger-title");
    title.set_ellipsize(gtk::pango::EllipsizeMode::End);
    title.set_tooltip_text(Some(&title_text));
    title.set_hexpand(true);
    let units = label(&format!("Amounts in {unit_name}"), "ledger-muted");
    units.set_ellipsize(gtk::pango::EllipsizeMode::End);

    let heading = gtk::Box::new(gtk::Orientation::Vertical, 3);
    heading.set_hexpand(true);
    heading.append(&title);
    heading.append(&units);
    bar.append(&heading);
    bar.append(search);
    bar.append(details);
    bar
}

fn connect_inspector(
    panes: &adw::OverlaySplitView,
    selection: &gtk::SingleSelection,
    table: &gtk::ColumnView,
    details: &gtk::Button,
    close: &gtk::Button,
) {
    let weak_panes = panes.downgrade();
    details.connect_clicked(move |_| {
        if let Some(panes) = weak_panes.upgrade() {
            panes.set_show_sidebar(true);
        }
    });
    let weak_panes = panes.downgrade();
    let weak_table = table.downgrade();
    close.connect_clicked(move |_| {
        if let Some(panes) = weak_panes.upgrade() {
            panes.set_show_sidebar(false);
        }
        if let Some(table) = weak_table.upgrade() {
            table.grab_focus();
        }
    });
    let weak_panes = panes.downgrade();
    let selected = selection.clone();
    table.connect_activate(move |_, position| {
        selected.set_selected(position);
        if let Some(panes) = weak_panes.upgrade() {
            panes.set_show_sidebar(true);
        }
    });
    let weak_details = details.downgrade();
    panes.connect_show_sidebar_notify(move |panes| {
        if let Some(details) = weak_details.upgrade() {
            details.set_visible(!panes.shows_sidebar());
        }
    });
    details.set_visible(!panes.shows_sidebar());

    let weak_details = details.downgrade();
    selection.connect_selected_item_notify(move |selection| {
        if let Some(details) = weak_details.upgrade() {
            details.set_sensitive(selection.selected_item().is_some());
        }
    });
    details.set_sensitive(selection.selected_item().is_some());
}

fn select(
    model: &gtk::FilterListModel,
    rows: &[Transaction],
    previous: Option<&Register>,
) -> gtk::SingleSelection {
    let selection = gtk::SingleSelection::builder()
        .model(model)
        .autoselect(true)
        .can_unselect(false)
        .build();
    if let Some(id) = previous.and_then(Register::selected_id) {
        let index = (0..model.n_items()).find(|&index| {
            let object = model
                .item(index)
                .and_downcast::<glib::BoxedAnyObject>()
                .expect("ledger row");
            identity(&rows[object.borrow::<Row>().index]) == Some(id)
        });
        if let Some(index) = index {
            selection.set_selected(index);
        }
    } else if model.n_items() != 0 {
        selection.set_selected(0);
    }
    selection
}
