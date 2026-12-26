//! The contacts of the address book: a table of them, and the selected one
//! in the inspector, with its payments and what can be done with it.

use std::rc::Rc;

use adw::prelude::*;

use super::payment::Form;
use super::table::{Align, Cell, Table, Width, tag_cell};
use super::widgets::{
    Fields, button, copy_button, inspector_head, inspector_part, label, mono_label, pair, vbox,
};
use super::{App, Page, View, widgets};
use crate::figures;
use crate::format;
use crate::model::{Contact, Time};

#[derive(Clone)]
struct Row {
    contact: Contact,
    payments: usize,
    last: Option<Time>,
    tag: Option<(String, &'static str, usize)>,
}

fn rows(app: &App) -> Vec<Row> {
    let (data, portfolio) = (app.data(), app.portfolio());
    data.contacts
        .iter()
        .map(|contact| {
            let (payments, last) = figures::contact_use(&portfolio, contact);
            let tag = contact.tags.first().map(|name| {
                let class = data.tag(name).map_or("tag-plain", |t| t.colour.css_class());
                (name.clone(), class, contact.tags.len() - 1)
            });
            Row {
                contact: contact.clone(),
                payments,
                last,
                tag,
            }
        })
        .collect()
}

/// The page of the address book
pub fn page(app: &Rc<App>) -> View {
    let table = Table::new(rows(app), true);
    table.column("Name", Width::Fill, Align::Start, |row: &Row| {
        Cell::text(&row.contact.name)
    });
    let address = table.column("Address", Width::Fixed(162), Align::Start, |row: &Row| {
        Cell::text(format::cut_address(&row.contact.address)).mono()
    });
    table.column("Network", Width::Fixed(116), Align::Start, |row: &Row| {
        Cell::text(row.contact.network.chain())
    });
    table.column("Tag", Width::Fixed(112), Align::Start, |row: &Row| {
        let tag = row.tag.as_ref();
        tag_cell(
            tag.map(|t| t.0.as_str()),
            tag.map(|t| t.1),
            tag.map_or(0, |t| t.2),
        )
    });
    table.column("Payments", Width::Fixed(96), Align::End, |row: &Row| {
        Cell::count(row.payments)
    });
    table.column(
        "Last payment",
        Width::Fixed(120),
        Align::End,
        |row: &Row| {
            row.last.map_or(Cell::empty(), |t| {
                Cell::text(format::day(t)).class("numeric")
            })
        },
    );

    View::of_table(
        app,
        &table,
        &super::table::responsive(&table.scrolled(), &[(730, address)]),
        "Contacts",
        |row| row.contact.name.clone(),
        |app, row| {
            app.set_selected_tx(None);
            if let Some(row) = row {
                inspect_contact(app, &row.contact);
            }
        },
    )
}

fn inspect_contact(app: &Rc<App>, contact: &Contact) {
    let body = vbox(0);
    let line = label(contact.network.chain(), &["dim-label"]);
    body.append(&inspector_head(&contact.name, &line));
    let fields = Fields::new();
    let address = mono_label(&format::address_groups(&contact.address));
    fields.with_button(
        "Address",
        &address,
        &copy_button(app, &contact.address, "address"),
    );
    fields.widget("Tags", &widgets::tag_chips(app, &contact.tags));
    let (payments, last) = figures::contact_use(&app.portfolio(), contact);
    let last = last.map_or_else(|| "none".to_string(), format::date);
    pair(
        &fields,
        ("Payments", &payments.to_string()),
        ("Last payment", &last),
    );
    body.append(&inspector_part("Details", &fields.widget));
    body.append(&inspector_part("Recent payments", &recent(app, contact)));

    let pay = button("Pay…", &["suggested-action"]);
    let (weak, network, address) = (Rc::downgrade(app), contact.network, contact.address.clone());
    pay.connect_clicked(move |_| {
        if let Some(app) = weak.upgrade() {
            app.show(Page::Payment(network));
            let form = app.page_state().and_then(|s| s.downcast::<Form>().ok());
            if let Some(form) = form {
                form.pay_to(&address);
            }
        }
    });
    let rename = button("Rename…", &[]);
    let weak = Rc::downgrade(app);
    rename.connect_clicked(move |_| {
        if let Some(app) = weak.upgrade() {
            app.toast("The prototype keeps the name: hw would ask for a new one");
        }
    });
    let delete = button("Delete…", &["destructive-action"]);
    let (weak, name) = (Rc::downgrade(app), contact.name.clone());
    delete.connect_clicked(move |_| {
        if let Some(app) = weak.upgrade() {
            confirm_delete(&app, &name);
        }
    });
    app.show_details("Contact", &body, &[pay, rename, delete]);
}

/// The last payments to or from the contact, the newest first
fn recent(app: &App, contact: &Contact) -> gtk::Widget {
    let portfolio = app.portfolio();
    let txs = figures::contact_payments(&portfolio, contact);
    if txs.is_empty() {
        return label("No payment yet.", &["dim-label"]).upcast();
    }
    let grid = gtk::Grid::builder()
        .column_spacing(12)
        .row_spacing(6)
        .build();
    for (row, tx) in txs.iter().take(6).enumerate() {
        let day = label(&format::day(tx.time), &["numeric", "dim-label"]);
        day.set_width_request(56);
        let title = label(&app.data().title_of(app.active(), tx), &[]);
        title.set_hexpand(true);
        title.set_ellipsize(gtk::pango::EllipsizeMode::End);
        let figure = widgets::markup(&format::figure_markup(tx.amount, app.unit()), &["numeric"]);
        figure.set_xalign(1.0);
        grid.attach(&day, 0, row as i32, 1, 1);
        grid.attach(&title, 1, row as i32, 1, 1);
        grid.attach(&figure, 2, row as i32, 1, 1);
    }
    grid.upcast()
}

fn confirm_delete(app: &Rc<App>, name: &str) {
    let dialog = adw::AlertDialog::new(
        Some("Delete the Contact?"),
        Some(&format!(
            "{name} leaves the address book. The payments to it stay in the wallet, named by their address."
        )),
    );
    dialog.add_responses(&[("cancel", "Cancel"), ("delete", "Delete")]);
    dialog.set_response_appearance("delete", adw::ResponseAppearance::Destructive);
    dialog.set_close_response("cancel");
    let (weak, name) = (Rc::downgrade(app), name.to_string());
    dialog.connect_response(None, move |_, answer| {
        let Some(app) = weak.upgrade() else { return };
        if answer != "delete" {
            return;
        }
        let Some(contact) = app.data().contacts.iter().find(|c| c.name == name).cloned() else {
            return;
        };
        app.update(|data| data.contacts.retain(|c| c.name != name));
        let undo = Rc::downgrade(&app);
        app.toast_with_undo(&format!("{name} is deleted"), move || {
            if let Some(app) = undo.upgrade() {
                app.update(|data| data.contacts.push(contact.clone()));
            }
        });
    });
    dialog.present(Some(&app.window));
}
