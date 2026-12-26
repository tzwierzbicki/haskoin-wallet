//! Receive: a dialog that gives out an unused address of a network and an
//! account, with its QR code, a copy button, and a label and a tag for it.

use std::rc::Rc;

use adw::prelude::*;

use super::App;
use super::widgets::{choice, copy_button, form, hbox, label, mono_label, qr_code, vbox};
use crate::figures;
use crate::format;
use crate::model::{Address, Kind, Network};

/// Show the dialog that gives out an address
pub fn present(app: &Rc<App>) {
    let networks = receiving_networks(app);
    let network = network_choice(app, &networks);
    let account = gtk::DropDown::from_strings(&[]);
    let shown = vbox(0);
    follow_choices(app, networks, &network, &account, &shown);
    network.set_hexpand(true);
    account.set_hexpand(true);
    let label_entry = gtk::Entry::builder()
        .placeholder_text("Who will pay, or for what")
        .hexpand(true)
        .build();
    let tag_names: Vec<String> = app.data().tags.iter().map(|t| t.name.clone()).collect();
    let tag = choice("No tag", &tag_names);
    tag.set_halign(gtk::Align::Start);

    let content = vbox(16);
    content.add_css_class("dialog-form");
    content.append(&form(&[
        ("Network", network.upcast()),
        ("Account", account.upcast()),
    ]));
    content.append(&shown);
    content.append(&form(&[
        ("Label", label_entry.upcast()),
        ("Tag", tag.upcast()),
    ]));
    let scroll = gtk::ScrolledWindow::builder()
        .hscrollbar_policy(gtk::PolicyType::Never)
        .propagate_natural_height(true)
        .child(&content)
        .build();
    let view = adw::ToolbarView::new();
    view.add_top_bar(&adw::HeaderBar::new());
    view.set_content(Some(&scroll));
    adw::Dialog::builder()
        .title("Receive")
        .content_width(560)
        .child(&view)
        .build()
        .present(Some(&app.window));
}

/// The networks of the portfolio; a portfolio with no address yet
/// receives on any network
fn receiving_networks(app: &App) -> Vec<Network> {
    let networks = app.portfolio().networks.clone();
    if networks.is_empty() {
        Network::ALL.to_vec()
    } else {
        networks
    }
}

/// The networks to choose from, the one of the page first chosen
fn network_choice(app: &App, networks: &[Network]) -> gtk::DropDown {
    let names: Vec<&str> = networks.iter().map(|n| n.chain()).collect();
    let choice = gtk::DropDown::from_strings(&names);
    let first = app.payment_network().unwrap_or(networks[0]);
    choice.set_selected(networks.iter().position(|n| *n == first).unwrap_or(0) as u32);
    choice
}

/// Offer the accounts of the network chosen, and show the address of the
/// account chosen, each time a choice changes
fn follow_choices(
    app: &Rc<App>,
    networks: Vec<Network>,
    network: &gtk::DropDown,
    account: &gtk::DropDown,
    shown: &gtk::Box,
) {
    let app = Rc::downgrade(app);
    let (network_widget, account_widget, address_box) =
        (network.downgrade(), account.downgrade(), shown.downgrade());
    let follow = Rc::new(move |network_changed: bool| {
        let (Some(app), Some(network), Some(account), Some(shown)) = (
            app.upgrade(),
            network_widget.upgrade(),
            account_widget.upgrade(),
            address_box.upgrade(),
        ) else {
            return;
        };
        let Some(&chosen) = networks.get(network.selected() as usize) else {
            return;
        };
        let kinds = chosen.kinds();
        if network_changed {
            let names: Vec<String> = kinds.iter().map(|k| kind_title(*k)).collect();
            let names: Vec<&str> = names.iter().map(String::as_str).collect();
            account.set_model(Some(&gtk::StringList::new(&names)));
            account.set_sensitive(names.len() > 1);
        }
        let kind = kinds[(account.selected() as usize).min(kinds.len() - 1)];
        show_address(&app, &shown, chosen, kind);
    });
    follow(true);
    let again = follow.clone();
    network.connect_selected_notify(move |_| again(true));
    account.connect_selected_notify(move |_| follow(false));
}

fn kind_title(kind: Kind) -> String {
    match kind {
        Kind::Bip84 => "bip84, segwit (bc1…)".into(),
        Kind::Bip44 => "bip44, legacy".into(),
    }
}

/// The first address of the account that nobody has paid yet
fn unused(app: &App, network: Network, kind: Kind) -> Option<Address> {
    let portfolio = app.portfolio();
    portfolio
        .addresses
        .iter()
        .filter(|a| a.network == network && a.kind() == kind && !a.is_change())
        .find(|a| !figures::address_use(&portfolio, &a.address).used())
        .cloned()
}

/// The address with its QR code, its path and a copy button
fn show_address(app: &Rc<App>, shown: &gtk::Box, network: Network, kind: Kind) {
    while let Some(child) = shown.first_child() {
        shown.remove(&child);
    }
    let Some(address) = unused(app, network, kind) else {
        let empty = label(
            "No unused address is available in this account.",
            &["dim-label"],
        );
        empty.set_wrap(true);
        shown.append(&empty);
        return;
    };
    let text = vbox(8);
    text.set_valign(gtk::Align::Center);
    text.append(&label("Receiving address", &["heading"]));
    let full = mono_label(&format::address_groups(&address.address));
    full.add_css_class("receive-address");
    text.append(&full);
    let path = vbox(2);
    path.append(&label("Derivation path", &["caption", "dim-label"]));
    path.append(&mono_label(&address.path));
    text.append(&path);
    let copy = copy_button(app, &address.address, "address");
    copy.remove_css_class("flat");
    copy.add_css_class("suggested-action");
    copy.set_halign(gtk::Align::Start);
    copy.set_child(Some(
        &adw::ButtonContent::builder()
            .icon_name("edit-copy-symbolic")
            .label("Copy Address")
            .build(),
    ));
    text.append(&copy);
    let details = hbox(20);
    details.add_css_class("receive-address-box");
    let qr = qr_code(&address.address, 156);
    qr.set_valign(gtk::Align::Center);
    details.append(&qr);
    details.append(&text);
    shown.append(&details);
}
