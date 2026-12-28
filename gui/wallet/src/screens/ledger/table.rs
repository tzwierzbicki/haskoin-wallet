//! Virtualized columns for a network history.

use super::record::{description, signed_amount, status, timestamp};
use super::{Row, Tab, filters, label};
use crate::format::{self, Unit};
use adw::prelude::*;
use gtk::glib;
use hw_client::Transaction;
use std::sync::Arc;
const MISSING: &str = "—";

pub(super) fn row_index(model: &gtk::FilterListModel, position: u32) -> usize {
    model
        .item(position)
        .and_downcast::<glib::BoxedAnyObject>()
        .expect("listing row")
        .borrow::<Row>()
        .index
}

/// A chain change can leave both filtered lists empty. GTK then only
/// signals the source change, but the count and empty message may differ.
pub(super) fn observe(
    model: &gtk::FilterListModel,
    update: impl Fn(&gtk::FilterListModel) + Clone + 'static,
) {
    update(model);
    let source = model.model().unwrap();
    let empty = update.clone();
    source.connect_items_changed(glib::clone!(
        #[weak]
        model,
        move |_, _, _, _| {
            if model.n_items() == 0 {
                empty(&model);
            }
        }
    ));
    model.connect_items_changed(move |model, _, _, _| update(model));
}

pub(super) fn register(
    table: &gtk::ColumnView,
    model: &gtk::FilterListModel,
    tab: Tab,
) -> adw::BreakpointBin {
    let (empty_title, no_matches) = match tab {
        Tab::Addresses => ("No addresses", "No matching addresses"),
        Tab::Coins => ("No coins", "No matching coins"),
        Tab::Transactions => ("No transactions", "No matching transactions"),
    };
    let rules: &[(i32, &[u32])] = match tab {
        Tab::Transactions => &[(760, &[2]), (680, &[2, 0])],
        Tab::Addresses if table.columns().n_items() == 5 => &[(600, &[3])],
        Tab::Addresses => &[(880, &[5]), (750, &[5, 3]), (600, &[5, 3, 0])],
        Tab::Coins => &[(850, &[2]), (750, &[2, 3]), (660, &[2, 3, 4])],
    };
    listing(table, model, (empty_title, no_matches), rules)
}

pub(super) fn listing(
    table: &gtk::ColumnView,
    model: &gtk::FilterListModel,
    (empty_title, no_matches): (&str, &str),
    rules: &[(i32, &[u32])],
) -> adw::BreakpointBin {
    let scroll = gtk::ScrolledWindow::builder()
        .child(table)
        .vexpand(true)
        .build();
    let empty = adw::StatusPage::builder()
        .title(empty_title)
        .icon_name("view-list-symbolic")
        .css_classes(["compact"])
        .build();
    let stack = gtk::Stack::builder()
        .vexpand(true)
        .hhomogeneous(false)
        .vhomogeneous(false)
        .build();
    stack.add_named(&scroll, Some("table"));
    stack.add_named(&empty, Some("empty"));

    let empty_title = empty_title.to_owned();
    let no_matches = no_matches.to_owned();
    let refresh = move |model: &gtk::FilterListModel, stack: &gtk::Stack| {
        stack.set_visible_child_name(if model.n_items() == 0 {
            empty.set_title(if model.model().unwrap().n_items() == 0 {
                &empty_title
            } else {
                &no_matches
            });
            "empty"
        } else {
            "table"
        });
    };
    let weak = stack.downgrade();
    observe(model, move |model| {
        if let Some(stack) = weak.upgrade() {
            refresh(model, &stack);
        }
    });

    // Use the area left for the table after both sidebars are laid out.
    let bin = adw::BreakpointBin::builder()
        .child(&stack)
        .width_request(470)
        // Leave room for the header and a row while the warning banner animates.
        .height_request(84)
        .vexpand(true)
        .build();
    let column = |index| {
        table
            .columns()
            .item(index)
            .and_downcast::<gtk::ColumnViewColumn>()
            .expect("ledger column")
    };
    // Each narrower breakpoint replaces the previous one.
    for (width, hidden) in rules {
        let fold = adw::Breakpoint::new(
            adw::BreakpointCondition::parse(&format!("max-width: {width}sp")).unwrap(),
        );
        for &index in *hidden {
            fold.add_setter(&column(index), "visible", Some(&false.to_value()));
        }
        bin.add_breakpoint(fold);
    }
    bin
}

pub(super) fn columns(
    rows: &Arc<[Transaction]>,
    selection: &gtk::SingleSelection,
    unit: Unit,
) -> gtk::ColumnView {
    let table = new_table(selection);
    column(
        &table,
        rows,
        "Date (UTC)",
        Some(108),
        "ledger-date",
        false,
        |label, tx| {
            let timestamp = timestamp(tx);
            let date = timestamp.map(|time| time.split('T').next().unwrap_or(time));
            label.set_text(date.unwrap_or(MISSING));
            label.set_tooltip_text(timestamp);
        },
    );
    column(
        &table,
        rows,
        "Description",
        None,
        "ledger-description",
        false,
        |label, tx| {
            let text = description(tx);
            label.set_text(text);
            label.set_tooltip_text(Some(text));
            if tx.label.is_empty() {
                label.remove_css_class("ledger-user-label");
            } else {
                label.add_css_class("ledger-user-label");
            }
        },
    );
    column(
        &table,
        rows,
        "Tags",
        Some(92),
        "ledger-tags",
        false,
        |label, tx| {
            let mut names = Vec::new();
            for name in filters::tags(tx) {
                if !names.contains(&name) {
                    names.push(name);
                }
            }
            match names.as_slice() {
                [] => label.set_text(MISSING),
                [only] => label.set_text(only),
                [first, rest @ ..] => label.set_text(&format!("{first} +{}", rest.len())),
            }
            label.set_tooltip_text((!names.is_empty()).then(|| names.join(", ")).as_deref());
        },
    );
    column(
        &table,
        rows,
        "Status",
        Some(109),
        "ledger-status",
        false,
        |label, tx| {
            let status = status(tx);
            label.set_text(status.title);
            label.set_css_classes(&["ledger-status", status.class]);
            label.set_tooltip_text(Some(&status.detail));
        },
    );
    amount_columns(&table, rows, unit);
    align_amount_headers(&table, 3);
    table
}

fn amount_columns(table: &gtk::ColumnView, rows: &Arc<[Transaction]>, unit: Unit) {
    for (title, width, class, value) in [
        (
            "Outgoing",
            104,
            "ledger-outgoing",
            outgoing as fn(&Transaction) -> Option<i64>,
        ),
        ("Incoming", 104, "ledger-incoming", incoming),
        ("Balance", 116, "ledger-balance", |tx| tx.balance),
    ] {
        // Reserve room for the largest figure, even with a long satoshi count.
        let largest = rows
            .iter()
            .filter_map(value)
            .map(i64::unsigned_abs)
            .max()
            .unwrap_or(0);
        let sample = format!("−{}", format::amount(largest, unit));
        let text_width = table.create_pango_layout(Some(&sample)).pixel_size().0;
        let width = width.max(text_width + if title == "Balance" { 32 } else { 20 });
        column(
            table,
            rows,
            title,
            Some(width),
            class,
            true,
            move |label, tx| {
                let text = value(tx).map(|sat| {
                    if title == "Outgoing" {
                        format::amount(sat.unsigned_abs(), unit)
                    } else {
                        signed_amount(sat, unit, false)
                    }
                });
                label.set_text(text.as_deref().unwrap_or(MISSING));
                label.set_tooltip_text(text.as_deref());
                label.set_css_classes(&[
                    "ledger-number",
                    class,
                    if text.is_some() {
                        "ledger-has-number"
                    } else {
                        "ledger-muted"
                    },
                ]);
            },
        );
    }
}

pub(super) fn tags(label: &gtk::Label, tags: &[hw_client::Tag]) {
    let names = tags
        .iter()
        .map(|t| t.name.as_str())
        .collect::<Vec<_>>()
        .join(", ");
    label.set_text(if names.is_empty() { MISSING } else { &names });
    label.set_tooltip_text((!names.is_empty()).then_some(names.as_str()));
}

pub(super) fn amount<T: 'static>(
    table: &gtk::ColumnView,
    rows: &Arc<[T]>,
    title: &str,
    unit: Unit,
    value: fn(&T) -> Option<u64>,
) {
    let largest = rows.iter().filter_map(value).max().unwrap_or_default();
    let width = table
        .create_pango_layout(Some(&format::amount(largest, unit)))
        .pixel_size()
        .0;
    column(
        table,
        rows,
        title,
        Some(120.max(width + 40)),
        "ledger-number",
        true,
        move |label, row| {
            let text = value(row).map(|sat| format::amount(sat, unit));
            label.set_text(text.as_deref().unwrap_or(MISSING));
            label.set_tooltip_text(text.as_deref());
            label.add_css_class("ledger-balance");
            label.add_css_class("ledger-has-number");
        },
    );
}

/// Each factory allocates widgets for visible cells and reuses them as the
/// table scrolls. Its indexed rows share the original transaction data.
pub(super) fn column<T: 'static>(
    table: &gtk::ColumnView,
    rows: &Arc<[T]>,
    title: &str,
    width: Option<i32>,
    class: &'static str,
    numeric: bool,
    bind: impl Fn(&gtk::Label, &T) + 'static,
) -> gtk::ColumnViewColumn {
    let factory = gtk::SignalListItemFactory::new();
    factory.connect_setup(move |_, object| {
        let item = object
            .downcast_ref::<gtk::ListItem>()
            .expect("ledger list item");
        let text = label("", class);
        text.set_ellipsize(gtk::pango::EllipsizeMode::End);
        text.set_xalign(if numeric { 1.0 } else { 0.0 });
        if class == "ledger-status" {
            text.set_halign(gtk::Align::Start);
        }
        item.set_child(Some(&text));
    });
    let rows = rows.clone();
    factory.connect_bind(move |_, object| {
        let item = object
            .downcast_ref::<gtk::ListItem>()
            .expect("ledger list item");
        let label = item
            .child()
            .and_downcast::<gtk::Label>()
            .expect("ledger cell");
        let row = item
            .item()
            .and_downcast::<glib::BoxedAnyObject>()
            .expect("ledger row");
        bind(&label, &rows[row.borrow::<Row>().index]);
    });
    let column = gtk::ColumnViewColumn::new(Some(title), Some(factory));
    if let Some(width) = width {
        column.set_fixed_width(width);
    } else {
        column.set_fixed_width(104);
        column.set_expand(true);
    }
    table.append_column(&column);
    column
}

/// GTK draws the headings as labels inside buttons and exposes no x-alignment
/// property on the columns. Keep the figure headings aligned with values.
pub(super) fn align_amount_headers(table: &gtk::ColumnView, numeric: u32) {
    let mut button = table.first_child().and_then(|header| header.first_child());
    let count = table.columns().n_items();
    for index in 0..count {
        let Some(current) = button else { break };
        if index >= count - numeric
            && let Some(label) = current
                .first_child()
                .and_then(|content| content.first_child())
                .and_downcast::<gtk::Label>()
        {
            label.set_hexpand(true);
            label.set_xalign(1.0);
        }
        button = current.next_sibling();
    }
}

fn outgoing(tx: &Transaction) -> Option<i64> {
    (tx.amount < 0 || tx.amount == 0 && matches!(tx.direction.as_str(), "outgoing" | "internal"))
        .then_some(tx.amount)
}

fn incoming(tx: &Transaction) -> Option<i64> {
    (tx.amount > 0 || tx.amount == 0 && tx.direction == "incoming").then_some(tx.amount)
}

pub(super) fn new_table(selection: &gtk::SingleSelection) -> gtk::ColumnView {
    let table = gtk::ColumnView::new(Some(selection.clone()));
    table.add_css_class("ledger-table");
    table.set_show_row_separators(true);
    table.set_reorderable(false);
    table.set_tab_behavior(gtk::ListTabBehavior::Item);
    table
}
