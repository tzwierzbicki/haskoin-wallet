//! A fixed-width inspector. Only build the active page, so navigating a
//! ledger never creates all the input and output widgets in the background.

mod address;
mod coin;
pub(super) mod directory;
mod entries;
mod order;
mod panel;
mod purpose;
mod source;
mod summary;

use std::{rc::Rc, sync::Arc};

use adw::prelude::*;
use gtk::{
    Orientation::{Horizontal, Vertical},
    glib,
};
use hw_client::{Tag, Transaction};

pub(super) use address::details as address_details;
pub(super) use coin::details as coin_details;
pub use panel::Details;
use panel::panel;

use super::{Row, label, record};
use crate::{
    format::{self, Unit},
    screens::{copy_button, wrapped},
    state::TagLocks,
};

#[derive(Clone, Copy)]
pub(super) struct Amounts<'a> {
    unit: Unit,
    name: &'a str,
}

impl Amounts<'_> {
    fn show(self, value: u64) -> String {
        format!("{} {}", format::amount(value, self.unit), self.name)
    }
}

pub(super) fn view(
    selection: &gtk::SingleSelection,
    rows: Arc<[Transaction]>,
    unit: Unit,
    unit_name: &str,
    close: &gtk::Button,
    tabs: &adw::ToggleGroup,
    edits: Rc<crate::screens::edit::Inline>,
) -> gtk::Box {
    let (inspector, content) = panel("Transaction details", close, Some(tabs));
    let unit_name = unit_name.to_owned();
    let render = Rc::new(
        move |selection: &gtk::SingleSelection, tabs: &adw::ToggleGroup| {
            let selected = selection
                .selected_item()
                .and_downcast::<glib::BoxedAnyObject>();
            let amounts = Amounts {
                unit,
                name: &unit_name,
            };
            edits.clear();
            tabs.set_sensitive(selected.is_some());
            let details = if let Some(row) = selected {
                let tx = &rows[row.borrow::<Row>().index];
                match tabs.active_name().as_deref() {
                    Some("outputs") => {
                        Details::without_footer(entries::outputs(tx, amounts, &edits.locks))
                    }
                    Some("inputs") => {
                        Details::without_footer(entries::inputs(tx, amounts, &edits.locks))
                    }
                    _ => summary::view(tx, amounts, tabs, &edits),
                }
            } else {
                Details::without_footer(section("Select a transaction to see its details."))
            };
            content.show(details);
        },
    );
    render(selection, tabs);
    let update = render.clone();
    let weak_tabs = tabs.downgrade();
    selection.connect_selected_item_notify(move |selection| {
        if let Some(tabs) = weak_tabs.upgrade() {
            update(selection, &tabs);
        }
    });
    let weak_selection = selection.downgrade();
    tabs.connect_active_notify(move |tabs| {
        if let Some(selection) = weak_selection.upgrade() {
            render(&selection, tabs);
        }
    });

    inspector
}

/// Coin and address details follow the selection, including when a filter
/// clears it. Drop the old widgets (and their copy targets) immediately.
pub(super) fn listing<T: 'static>(
    selection: &gtk::SingleSelection,
    rows: Arc<[T]>,
    unit: Unit,
    currency: &str,
    close: &gtk::Button,
    (title, empty): (&str, &'static str),
    details: impl Fn(&T, Amounts<'_>) -> Details + 'static,
) -> gtk::Box {
    let currency = currency.to_owned();
    selected(selection, rows, close, (title, empty), move |row| {
        details(
            row,
            Amounts {
                unit,
                name: &currency,
            },
        )
    })
}

pub(super) fn selected<T: 'static>(
    selection: &gtk::SingleSelection,
    rows: Arc<[T]>,
    close: &gtk::Button,
    (title, empty): (&str, &'static str),
    details: impl Fn(&T) -> Details + 'static,
) -> gtk::Box {
    let (inspector, content) = panel(title, close, None);
    let update = move |selection: &gtk::SingleSelection| {
        let details = match selection
            .selected_item()
            .and_downcast::<glib::BoxedAnyObject>()
        {
            Some(row) => details(&rows[row.borrow::<Row>().index]),
            None => Details::without_footer(section(empty)),
        };
        content.show(details);
    };
    update(selection);
    selection.connect_selected_item_notify(update);
    inspector
}

pub(super) fn tabs(previous: Option<&adw::ToggleGroup>) -> adw::ToggleGroup {
    let tabs = adw::ToggleGroup::builder()
        .homogeneous(true)
        .css_classes(["inspector-tabs"])
        .build();
    for (name, title) in [
        ("summary", "Summary"),
        ("outputs", "Outputs"),
        ("inputs", "Inputs"),
    ] {
        tabs.add(adw::Toggle::builder().name(name).label(title).build());
    }
    if let Some(previous) = previous {
        tabs.set_active(previous.active());
    }
    tabs
}

fn section(title: &str) -> gtk::Box {
    let body = gtk::Box::new(Vertical, 8);
    body.add_css_class("inspector-section");
    if !title.is_empty() {
        body.append(&wrapped(title, "heading"));
    }
    body
}

fn empty_tag_section() -> gtk::Box {
    let row = section("");
    row.add_css_class("inspector-tags");
    row.update_property(&[gtk::accessible::Property::Label("Tags")]);
    row
}

fn tag_section(chips: &impl IsA<gtk::Widget>) -> gtk::Box {
    let row = empty_tag_section();
    row.append(chips);
    row
}

fn field(name: &str, value: &str) -> gtk::Box {
    let row = gtk::Box::new(Horizontal, 10);
    let key = label(name, "ledger-muted");
    key.set_valign(gtk::Align::Start);
    let value = wrapped(value, "inspector-value");
    value.set_xalign(1.);
    value.set_hexpand(true);
    value.set_selectable(true);
    row.append(&key);
    row.append(&value);
    row
}

/// Wrap visually, keeping the clipboard value byte for byte as supplied by hw.
fn identifier(name: &str, text: &str) -> gtk::Box {
    let item = gtk::Box::new(Vertical, 3);
    let heading = gtk::Box::new(Horizontal, 6);
    let title = wrapped(name, "inspector-key");
    title.set_hexpand(true);
    heading.append(&title);
    heading.append(&copy_button(name, text));
    item.append(&heading);
    let value = wrapped(text, "ledger-identifier");
    value.set_selectable(true);
    item.append(&value);
    item
}

fn tags(tags: &[Tag], address_locks: Option<&TagLocks>) -> adw::WrapBox {
    let list = adw::WrapBox::builder()
        .child_spacing(6)
        .line_spacing(5)
        .build();
    for tag in tags {
        let chip = super::tag::chip(tag);
        if address_locks.is_some_and(|locks| locks.is_locking(&tag.name)) {
            chip.append(&super::tag::lock_icon(true));
        }
        list.append(&chip);
    }
    list
}
