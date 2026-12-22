//! The tags: a table of them with where each is used, and the selected
//! one in the inspector, with whether it locks its coins.

use std::rc::Rc;

use adw::prelude::*;

use super::table::{Align, Cell, Table, Width};
use super::widgets::{Fields, button, hbox, inspector_head, inspector_part, label, pair, vbox};
use super::{App, View, widgets};
use crate::figures::{self, TagUse};
use crate::model::Tag;

#[derive(Clone)]
struct Row {
    tag: Tag,
    usage: TagUse,
}

fn rows(app: &App) -> Vec<Row> {
    let (data, portfolio) = (app.data(), app.portfolio());
    data.tags
        .iter()
        .map(|tag| Row {
            tag: tag.clone(),
            usage: figures::tag_use(&data, &portfolio, &tag.name),
        })
        .collect()
}

/// A count of where a tag is used
type UseCount = fn(&TagUse) -> usize;

/// The page of the tags
pub fn page(app: &Rc<App>) -> View {
    let table = Table::new(rows(app), true);
    table.column("Tag", Width::Fill, Align::Start, |row: &Row| {
        Cell::text(&row.tag.name).mark(row.tag.colour.css_class())
    });
    table.column(
        "Locks coins",
        Width::Fixed(116),
        Align::Start,
        |row: &Row| {
            if row.tag.locks_coins {
                Cell::text("Yes")
            } else {
                Cell::text("No").dim()
            }
        },
    );
    let counts: [(&str, UseCount); 3] = [
        ("Addresses", |u| u.addresses),
        ("Contacts", |u| u.contacts),
        ("Transactions", |u| u.transactions),
    ];
    for (title, count) in counts {
        table.column(title, Width::Fixed(116), Align::End, move |row: &Row| {
            Cell::count(count(&row.usage))
        });
    }

    View::of_table(
        app,
        &table,
        &table.scrolled(),
        "Tags",
        |row| row.tag.name.clone(),
        |app, row| {
            app.set_selected_tx(None);
            if let Some(row) = row {
                inspect_tag(app, &row.tag, row.usage);
            }
        },
    )
}

fn inspect_tag(app: &Rc<App>, tag: &Tag, usage: TagUse) {
    let body = vbox(0);
    let line = hbox(8);
    line.append(&widgets::mark(tag.colour.css_class()));
    line.append(&label(
        if tag.locks_coins {
            "Locks the coins at its addresses"
        } else {
            "Leaves its coins free"
        },
        &["dim-label"],
    ));
    body.append(&inspector_head(&tag.name, &line));
    let fields = Fields::new();
    let locks = gtk::Switch::builder()
        .active(tag.locks_coins)
        .halign(gtk::Align::Start)
        .build();
    let (weak, name) = (Rc::downgrade(app), tag.name.clone());
    locks.connect_state_set(move |_, on| {
        if let Some(app) = weak.upgrade() {
            app.update(|data| {
                if let Some(tag) = data.tags.iter_mut().find(|t| t.name == name) {
                    tag.locks_coins = on;
                }
            });
        }
        gtk::glib::Propagation::Proceed
    });
    let note = label(
        "Only a payment that names the tag spends a coin it locks.",
        &["caption", "dim-label"],
    );
    note.set_wrap(true);
    let lock = vbox(6);
    lock.append(&locks);
    lock.append(&note);
    fields.widget("Locks its coins", &lock);
    pair(
        &fields,
        ("Addresses", &usage.addresses.to_string()),
        ("Contacts", &usage.contacts.to_string()),
    );
    fields.text("Transactions", &usage.transactions.to_string());
    body.append(&inspector_part("Details", &fields.widget));
    let rename = button("Rename…", &[]);
    let weak = Rc::downgrade(app);
    rename.connect_clicked(move |_| {
        if let Some(app) = weak.upgrade() {
            app.toast("The prototype keeps the name: hw would ask for a new one");
        }
    });
    let delete = button("Delete…", &["destructive-action"]);
    let weak = Rc::downgrade(app);
    delete.connect_clicked(move |_| {
        if let Some(app) = weak.upgrade() {
            app.toast("The prototype deletes nothing: hw would ask first");
        }
    });
    app.show_details("Tag", &body, &[rename, delete]);
}
