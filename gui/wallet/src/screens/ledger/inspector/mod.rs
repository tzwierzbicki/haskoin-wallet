//! A fixed-width inspector. Only build the active page, so navigating a
//! ledger never creates all the input and output widgets in the background.

mod address;
mod coin;
mod entries;
mod order;
mod purpose;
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

use super::{Row, label, record};
use crate::format::{self, Unit};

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
) -> gtk::Box {
    let (inspector, scroll) = panel("Transaction details", close, Some(tabs));
    let unit_name = unit_name.to_owned();
    let refresh = move |selection: &gtk::SingleSelection, tabs: &adw::ToggleGroup| {
        let selected = selection
            .selected_item()
            .and_downcast::<glib::BoxedAnyObject>();
        let amounts = Amounts {
            unit,
            name: &unit_name,
        };
        tabs.set_sensitive(selected.is_some());
        if let Some(row) = selected {
            let tx = &rows[row.borrow::<Row>().index];
            match tabs.active_name().as_deref() {
                Some("outputs") => entries::outputs(tx, amounts),
                Some("inputs") => entries::inputs(tx, amounts),
                _ => summary::view(tx, amounts, tabs),
            }
        } else {
            section("Select a transaction to see its details.")
        }
    };
    let render = Rc::new(
        move |selection: &gtk::SingleSelection, tabs: &adw::ToggleGroup| {
            scroll.set_child(Some(&refresh(selection, tabs)));
            scroll.vadjustment().set_value(0.);
            scroll.hadjustment().set_value(0.);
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
    details: fn(&T, Amounts<'_>) -> gtk::Box,
) -> gtk::Box {
    let (panel, scroll) = panel(title, close, None);
    let currency = currency.to_owned();
    let update = move |selection: &gtk::SingleSelection| {
        let content = match selection
            .selected_item()
            .and_downcast::<glib::BoxedAnyObject>()
        {
            Some(row) => details(
                &rows[row.borrow::<Row>().index],
                Amounts {
                    unit,
                    name: &currency,
                },
            ),
            None => section(empty),
        };
        scroll.set_child(Some(&content));
        scroll.vadjustment().set_value(0.);
        scroll.hadjustment().set_value(0.);
    };
    update(selection);
    selection.connect_selected_item_notify(update);
    panel
}

fn panel(
    title: &str,
    close: &gtk::Button,
    tabs: Option<&adw::ToggleGroup>,
) -> (gtk::Box, gtk::ScrolledWindow) {
    let heading = label(title, "ledger-inspector-title");
    heading.set_hexpand(true);
    let header = gtk::Box::new(Horizontal, 8);
    header.add_css_class("ledger-inspector-header");
    header.append(&heading);
    header.append(close);

    // Never propagate an identifier's minimum width to the split view.
    let scroll = gtk::ScrolledWindow::builder()
        .vexpand(true)
        .hscrollbar_policy(gtk::PolicyType::Automatic)
        .build();
    let overlay = adw::ToastOverlay::new();
    overlay.set_child(Some(&scroll));
    overlay.set_vexpand(true);
    let inspector = gtk::Box::new(Vertical, 0);
    inspector.add_css_class("ledger-inspector");
    inspector.append(&header);
    if let Some(tabs) = tabs {
        inspector.append(tabs);
    }
    inspector.append(&overlay);
    (inspector, scroll)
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

fn wrapped(text: &str, class: &str) -> gtk::Label {
    let label = label(text, class);
    label.set_wrap(true);
    label.set_wrap_mode(gtk::pango::WrapMode::WordChar);
    // A hyphen inserted at a line break looks like part of an address or ID.
    let attributes = gtk::pango::AttrList::new();
    attributes.insert(gtk::pango::AttrInt::new_insert_hyphens(false));
    label.set_attributes(Some(&attributes));
    label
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

fn copy_button(what: &str, text: &str) -> gtk::Button {
    let title = format!("Copy {what}");
    let button = gtk::Button::builder()
        .icon_name("edit-copy-symbolic")
        .css_classes(["flat", "inspector-copy"])
        .tooltip_text(&title)
        .valign(gtk::Align::Center)
        .build();
    button.update_property(&[gtk::accessible::Property::Label(&title)]);
    let value = text.to_owned();
    let message = format!("{what} copied");
    button.connect_clicked(move |button| {
        button.clipboard().set_text(&value);
        if let Some(overlay) = button
            .ancestor(adw::ToastOverlay::static_type())
            .and_downcast::<adw::ToastOverlay>()
        {
            overlay.add_toast(adw::Toast::builder().title(&message).timeout(2).build());
        }
    });
    button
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

fn tags(tags: &[Tag]) -> adw::WrapBox {
    let list = adw::WrapBox::builder()
        .child_spacing(6)
        .line_spacing(5)
        .build();
    for tag in tags {
        let badge = gtk::Box::new(Horizontal, 5);
        badge.add_css_class("inspector-tag");
        if let Some(color) = tag.color.as_deref() {
            let dot = gtk::Box::new(Horizontal, 0);
            dot.set_valign(gtk::Align::Center);
            dot.add_css_class("tag-dot");
            match color {
                "red" | "green" | "yellow" | "blue" | "magenta" | "cyan" => {
                    dot.add_css_class(color)
                }
                _ => (),
            }
            badge.append(&dot);
        }
        badge.append(&wrapped(&tag.name, "tag-name"));
        list.append(&badge);
    }
    list
}
