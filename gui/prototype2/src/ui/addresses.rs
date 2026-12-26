//! The addresses of a network that the portfolio gave out: what each
//! received, in how many transactions, and whether it is used. The
//! inspector shows the address with its QR code.

use std::rc::Rc;

use adw::prelude::*;

use super::network::{TABLES_NARROW, TabView};
use super::table::{Align, Cell, Table, Width, tag_cell};
use super::widgets::{
    self, Fields, copy_button, inspector_part, label, mono_label, pair, qr_code, vbox,
};
use super::{App, View};
use crate::figures::{self, AddressUse};
use crate::format;
use crate::model::{Address, Network};

#[derive(Clone)]
struct Row {
    address: Address,
    usage: AddressUse,
    tag: Option<(String, &'static str, usize)>,
}

fn rows(app: &App, network: Network) -> Vec<Row> {
    let (data, portfolio) = (app.data(), app.portfolio());
    portfolio
        .addresses
        .iter()
        .filter(|a| a.network == network)
        .map(|address| {
            let tag = address.tags.first().map(|name| {
                let class = data.tag(name).map_or("tag-plain", |t| t.colour.css_class());
                (name.clone(), class, address.tags.len() - 1)
            });
            Row {
                address: address.clone(),
                usage: figures::address_use(&portfolio, &address.address),
                tag,
            }
        })
        .collect()
}

/// The addresses of a network, the receiving ones first
pub fn view(app: &Rc<App>, network: Network) -> TabView {
    let table = Table::new(rows(app, network), true);
    let unit = app.unit();
    let path = table.column("Path", Width::Fixed(116), Align::Start, |row: &Row| {
        Cell::text(&row.address.path).mono()
    });
    table.column("Address", Width::Fixed(162), Align::Start, |row: &Row| {
        Cell::text(format::cut_address(&row.address.address)).mono()
    });
    table.column("Label", Width::Fill, Align::Start, |row: &Row| {
        match (&row.address.label, row.address.is_change()) {
            (Some(label), _) => Cell::text(label),
            (None, true) => Cell::text("change address").dim(),
            (None, false) => Cell::empty(),
        }
    });
    let tags = table.column("Tags", Width::Fixed(112), Align::Start, |row: &Row| {
        let tag = row.tag.as_ref();
        tag_cell(
            tag.map(|t| t.0.as_str()),
            tag.map(|t| t.1),
            tag.map_or(0, |t| t.2),
        )
    });
    table.column(
        "Received",
        Width::Fixed(108),
        Align::End,
        move |row: &Row| Cell::figure(row.usage.received, unit),
    );
    table.column(
        "Transactions",
        Width::Fixed(112),
        Align::End,
        |row: &Row| Cell::count(row.usage.transactions),
    );
    table.column("Use", Width::Fixed(92), Align::Start, |row: &Row| {
        if row.usage.used() {
            Cell::text("Used")
        } else {
            Cell::text("Unused").dim()
        }
    });

    let view = View::of_table(
        app,
        &table,
        &table.scrolled(),
        "Addresses",
        |row| format!("addr:{}", row.address.address),
        |app, row| {
            app.set_selected_tx(None);
            match row {
                Some(row) => inspect_address(app, &row.address, row.usage),
                None => app.show_details(
                    "Address",
                    &label("No address is selected.", &["dim-label"]),
                    &[],
                ),
            }
        },
    );
    TabView {
        view,
        leaving: vec![(TABLES_NARROW, tags), (710, path)],
    }
}

fn inspect_address(app: &Rc<App>, address: &Address, usage: AddressUse) {
    let body = vbox(0);
    let head = vbox(12);
    head.add_css_class("inspector-head");
    let code = qr_code(&address.address, 168);
    code.set_halign(gtk::Align::Center);
    head.append(&code);
    let line = gtk::Box::new(gtk::Orientation::Horizontal, 8);
    let full = mono_label(&format::address_groups(&address.address));
    full.set_hexpand(true);
    line.append(&full);
    let copy = copy_button(app, &address.address, "address");
    copy.set_valign(gtk::Align::Start);
    line.append(&copy);
    head.append(&line);
    body.append(&head);
    let fields = Fields::new();
    pair(
        &fields,
        ("Path", &address.path),
        ("Type", address.kind().name()),
    );
    fields.text(
        "Label",
        address.label.as_deref().unwrap_or(if address.is_change() {
            "change address"
        } else {
            "none"
        }),
    );
    fields.widget("Tags", &widgets::tag_chips(app, &address.tags));
    let received = format::amount(usage.received, app.unit(), address.network);
    pair(
        &fields,
        ("Received", &received),
        ("Transactions", &usage.transactions.to_string()),
    );
    body.append(&inspector_part("Details", &fields.widget));
    let title = if usage.used() {
        "Address"
    } else {
        "Unused Address"
    };
    app.show_details(title, &body, &[]);
}
