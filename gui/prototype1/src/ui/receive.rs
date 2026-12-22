//! Receive: an unused address with its QR code, its label and its tags,
//! for a network and a kind of account, and the other unused addresses.

use std::rc::Rc;

use adw::prelude::*;

use super::App;
use super::widgets::{self, button, column, group, label, property, qr_code, tag_pills, vbox};
use crate::format;
use crate::model::{Address, Kind, Network};

pub fn page(app: &Rc<App>) -> adw::NavigationPage {
    let networks = app.portfolio().networks.clone();
    let column = column();
    if networks.is_empty() {
        column.append(
            &adw::StatusPage::builder()
                .icon_name("network-receive-symbolic")
                .title("No addresses yet")
                .description("The prototype has no address for this portfolio.")
                .build(),
        );
        return widgets::page("Receive", &column).page;
    }
    let names: Vec<&str> = networks.iter().map(|n| n.name()).collect();
    let network = adw::ComboRow::builder()
        .title("Network")
        .model(&gtk::StringList::new(&names))
        .build();
    let kind = adw::ComboRow::builder().title("Account").build();
    let choose = group("Receive On");
    choose.add(&network);
    choose.add(&kind);
    let shown = vbox(24);
    column.append(&choose);
    column.append(&shown);

    let fill_kinds = {
        let (network, kind) = (network.clone(), kind.clone());
        let networks = networks.clone();
        move || {
            let chosen = networks[network.selected() as usize];
            let kinds: Vec<String> = chosen.kinds().iter().map(|k| kind_title(*k)).collect();
            let kinds: Vec<&str> = kinds.iter().map(String::as_str).collect();
            kind.set_model(Some(&gtk::StringList::new(&kinds)));
            kind.set_sensitive(kinds.len() > 1);
        }
    };
    fill_kinds();
    let show = {
        let (weak, network, kind, shown) = (
            Rc::downgrade(app),
            network.clone(),
            kind.clone(),
            shown.clone(),
        );
        move || {
            let Some(app) = weak.upgrade() else { return };
            let chosen = networks[network.selected() as usize];
            let kind = chosen.kinds()[(kind.selected() as usize).min(chosen.kinds().len() - 1)];
            show_addresses(&app, &shown, chosen, kind, 0);
        }
    };
    show();
    let show = Rc::new(show);
    let again = show.clone();
    network.connect_selected_notify(move |_| {
        fill_kinds();
        again();
    });
    kind.connect_selected_notify(move |_| show());
    widgets::page("Receive", &column).page
}

fn kind_title(kind: Kind) -> String {
    match kind {
        Kind::Bip84 => "bip84 · segwit, bc1…".into(),
        Kind::Bip44 => "bip44 · legacy".into(),
    }
}

fn unused(app: &App, network: Network, kind: Kind) -> Vec<Address> {
    app.portfolio()
        .unused
        .iter()
        .filter(|a| a.network == network && a.kind == kind)
        .cloned()
        .collect()
}

/// The chosen address in large, then the other unused ones
fn show_addresses(app: &Rc<App>, shown: &gtk::Box, network: Network, kind: Kind, index: usize) {
    while let Some(child) = shown.first_child() {
        shown.remove(&child);
    }
    let addresses = unused(app, network, kind);
    let Some(address) = addresses.get(index) else {
        shown.append(&label(
            "No unused address of this kind yet.",
            &["dim-label"],
        ));
        return;
    };
    shown.append(&address_card(app, shown, &addresses, index));
    shown.append(&about(app, address));
    let others = group("Unused Addresses");
    others.set_description(Some(
        "Each address is for one payment. hw gives out at most 20 unused addresses in a row.",
    ));
    for (i, other) in addresses.iter().enumerate() {
        let row = adw::ActionRow::builder()
            .title(format::address_groups(&other.address))
            .subtitle(match &other.label {
                Some(label) => format!("{} · “{label}”", other.path),
                None => other.path.clone(),
            })
            .use_markup(false)
            .activatable(i != index)
            .build();
        row.add_css_class("address-row");
        if !other.tags.is_empty() {
            row.add_suffix(&tag_pills(app, &other.tags));
        }
        if i == index {
            row.add_suffix(&gtk::Image::from_icon_name("object-select-symbolic"));
        }
        let (weak, shown) = (Rc::downgrade(app), shown.downgrade());
        row.connect_activated(move |_| {
            if let (Some(app), Some(shown)) = (weak.upgrade(), shown.upgrade()) {
                show_addresses(&app, &shown, network, kind, i);
            }
        });
        others.add(&row);
    }
    shown.append(&others);
}

/// The QR code, the address in groups of four, and the buttons
fn address_card(app: &Rc<App>, shown: &gtk::Box, addresses: &[Address], index: usize) -> gtk::Box {
    let address = &addresses[index];
    let text = vbox(12);
    text.set_valign(gtk::Align::Center);
    text.set_hexpand(true);
    text.append(&label(
        &format!("{} · unused", address.path),
        &["caption-heading", "dim-label"],
    ));
    let groups = label(
        &format::address_groups(&address.address),
        &["address-large", "monospace"],
    );
    groups.set_wrap(true);
    groups.set_selectable(true);
    text.append(&groups);
    let copy = button("Copy Address", &["pill", "suggested-action"]);
    let (weak, value) = (Rc::downgrade(app), address.address.clone());
    copy.connect_clicked(move |copy| {
        copy.clipboard().set_text(&value);
        if let Some(app) = weak.upgrade() {
            app.toast("The address is copied");
        }
    });
    let next = button("New Address", &["pill"]);
    let next_index = (index + 1) % addresses.len();
    let next_path = addresses[next_index].path.clone();
    let (weak, shown, network, kind) = (
        Rc::downgrade(app),
        shown.downgrade(),
        address.network,
        address.kind,
    );
    next.connect_clicked(move |_| {
        if let (Some(app), Some(shown)) = (weak.upgrade(), shown.upgrade()) {
            show_addresses(&app, &shown, network, kind, next_index);
            app.toast(&format!("The next unused address is {next_path}"));
        }
    });
    let buttons = widgets::hbox(10);
    buttons.append(&copy);
    buttons.append(&next);
    text.append(&buttons);

    let card = widgets::hbox(28);
    card.add_css_class("card");
    card.add_css_class("receive-card");
    card.append(&qr_code(&address.address, 220));
    card.append(&text);
    card
}

/// The label and the tags of the address
fn about(app: &Rc<App>, address: &Address) -> adw::PreferencesGroup {
    let about = group("About This Address");
    about.set_description(Some(
        "A label says who pays this address, and comes back on the payment.",
    ));
    let entry = adw::EntryRow::builder()
        .title("Label")
        .text(address.label.as_deref().unwrap_or(""))
        .show_apply_button(true)
        .build();
    let (weak, value) = (Rc::downgrade(app), address.address.clone());
    entry.connect_apply(move |entry| {
        let Some(app) = weak.upgrade() else { return };
        let text = entry.text().trim().to_string();
        app.update_portfolio(|p| {
            if let Some(a) = p.unused.iter_mut().find(|a| a.address == value) {
                a.label = (!text.is_empty()).then_some(text);
            }
        });
        app.toast("The label is saved");
    });
    about.add(&entry);
    let tags = property("Tags", if address.tags.is_empty() { "none" } else { "" });
    if !address.tags.is_empty() {
        tags.add_suffix(&tag_pills(app, &address.tags));
    }
    about.add(&tags);
    about
}
