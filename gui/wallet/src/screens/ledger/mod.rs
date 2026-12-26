//! Network transaction history with a searchable register and record inspector.

mod inspector;
mod record;
mod table;
#[cfg(test)]
mod tests;

use std::{cell::RefCell, rc::Rc};

use adw::prelude::*;
use gtk::{gio, glib};
use hw_client::Transaction;

use super::label;
use crate::format::{self, Unit};

use record::{description, direction};

/// Retain the query and the selected record across a refresh or unit change.
/// Positions alone are unstable as new entries can appear above the selection.
pub struct Register {
    search: gtk::SearchEntry,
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
    let search = gtk::SearchEntry::builder()
        .placeholder_text("Search transactions")
        .width_chars(17)
        .max_width_chars(17)
        .tooltip_text("Search descriptions, identifiers and tags (Ctrl+F)")
        .valign(gtk::Align::Center)
        .build();
    search.update_property(&[gtk::accessible::Property::Label("Search transactions")]);
    if let Some(old) = &previous {
        search.set_text(&old.search.text());
    }
    let model = search_model(&search, &rows);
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
    content.append(&table::register(&table, &model, rows.len()));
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
    let date = table
        .columns()
        .item(0)
        .and_downcast::<gtk::ColumnViewColumn>()
        .expect("date column");
    for width in [990, 680] {
        let fold = adw::Breakpoint::new(
            adw::BreakpointCondition::parse(&format!("max-width: {width}sp")).unwrap(),
        );
        fold.add_setter(&panes, "collapsed", Some(&true.to_value()));
        fold.add_setter(&panes, "show-sidebar", Some(&false.to_value()));
        if width == 680 {
            fold.add_setter(&date, "visible", Some(&false.to_value()));
        }
        view.add_breakpoint(fold);
    }

    let register = Register {
        search: search.clone(),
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

fn terms(search: &gtk::SearchEntry) -> Vec<String> {
    search
        .text()
        .split_whitespace()
        .map(str::to_lowercase)
        .collect()
}

fn search_model(search: &gtk::SearchEntry, rows: &[Transaction]) -> gtk::FilterListModel {
    let source = gio::ListStore::new::<glib::BoxedAnyObject>();
    let items: Vec<_> = rows
        .iter()
        .enumerate()
        .map(|(index, tx)| {
            let mut fields = vec![tx.label.as_str(), description(tx), direction(tx)];
            fields.extend(tx.txid.as_deref());
            fields.extend(
                tx.pending
                    .as_ref()
                    .map(|pending| pending.nosighash.as_str()),
            );
            fields.extend(tx.tags.iter().map(|tag| tag.name.as_str()));
            glib::BoxedAnyObject::new(Row {
                index,
                search: fields.join("\n").to_lowercase(),
            })
        })
        .collect();
    source.extend_from_slice(&items);
    let words = Rc::new(RefCell::new(terms(search)));
    let query = words.clone();
    let filter = gtk::CustomFilter::new(move |item| {
        let row = item
            .downcast_ref::<glib::BoxedAnyObject>()
            .expect("ledger row")
            .borrow::<Row>();
        query.borrow().iter().all(|term| row.search.contains(term))
    });
    let model = gtk::FilterListModel::new(Some(source), Some(filter.clone()));
    search.connect_search_changed(move |search| {
        *words.borrow_mut() = terms(search);
        filter.changed(gtk::FilterChange::Different);
    });
    model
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
