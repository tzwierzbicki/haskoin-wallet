//! Preferences: the unit and the style, and the networks with their
//! servers. A network is shown when its key host-NET of the configuration
//! of hw names a server, local, or offline; none hides it. So each network
//! is one row: its switch shows or hides it, and its entry holds the
//! server.

use std::rc::Rc;

use adw::prelude::*;

use super::{App, window};
use crate::model::Unit;

/// The networks of hw, and the server of each in the prototype
const NETWORKS: [(&str, &str, Option<&str>); 8] = [
    ("btc", "Bitcoin", Some("https://api.haskoin.com/btc/")),
    ("bch", "Bitcoin Cash", Some("https://api.haskoin.com/bch/")),
    ("btctest", "Bitcoin testnet3, deprecated", None),
    ("btctest4", "Bitcoin testnet4", Some("local")),
    ("btcreg", "Bitcoin regtest", None),
    ("bchtest3", "Bitcoin Cash testnet3", None),
    ("bchtest4", "Bitcoin Cash testnet4", None),
    ("bchreg", "Bitcoin Cash regtest", None),
];

/// Show the preferences dialog
pub fn present(app: &Rc<App>) {
    let dialog = adw::PreferencesDialog::new();
    dialog.add(&general(app));
    dialog.add(&networks());
    dialog.present(Some(&app.window));
}

fn general(app: &Rc<App>) -> adw::PreferencesPage {
    let unit = adw::ComboRow::builder()
        .title("Unit")
        .subtitle("Of every amount; the status bar changes it too")
        .model(&gtk::StringList::new(&[
            "btc or bch, whole coins",
            "bit, a millionth of a coin",
            "sat",
        ]))
        .build();
    let index = Unit::ALL.iter().position(|u| *u == app.unit()).unwrap_or(0);
    unit.set_selected(index as u32);
    let weak = Rc::downgrade(app);
    unit.connect_selected_notify(move |row| {
        if let Some(app) = weak.upgrade() {
            app.set_unit(Unit::ALL[row.selected() as usize]);
        }
    });
    let style = adw::ComboRow::builder()
        .title("Style")
        .model(&gtk::StringList::new(&[
            "Follow the system",
            "Light",
            "Dark",
        ]))
        .build();
    style.set_selected(match adw::StyleManager::default().color_scheme() {
        adw::ColorScheme::ForceLight => 1,
        adw::ColorScheme::ForceDark => 2,
        _ => 0,
    });
    style.connect_selected_notify(|row| {
        let choice = ["system", "light", "dark"][row.selected() as usize % 3];
        window::set_style(choice);
    });
    let amounts = adw::PreferencesGroup::builder().title("Display").build();
    amounts.add(&unit);
    amounts.add(&style);
    let page = adw::PreferencesPage::builder()
        .title("General")
        .icon_name("emblem-system-symbolic")
        .build();
    page.add(&amounts);
    page
}

fn networks() -> adw::PreferencesPage {
    let group = adw::PreferencesGroup::builder()
        .title("Networks")
        .description(
            "hw shows a network that has a server: the address of a haskoin-store, local for the indexer of hw, \
             or offline for a computer that signs. A hidden network keeps its portfolios.",
        )
        .build();
    for (name, chain, server) in NETWORKS {
        group.add(&network_row(name, chain, server));
    }
    let page = adw::PreferencesPage::builder()
        .title("Networks")
        .name("networks")
        .icon_name("network-server-symbolic")
        .build();
    page.add(&group);
    page
}

fn network_row(name: &str, chain: &str, server: Option<&str>) -> adw::ExpanderRow {
    let row = adw::ExpanderRow::builder()
        .title(name)
        .subtitle(server.map_or_else(|| format!("{chain}, hidden"), |s| format!("{chain}, {s}")))
        .use_markup(false)
        .show_enable_switch(true)
        .enable_expansion(server.is_some())
        .build();
    let entry = adw::EntryRow::builder()
        .title("Server")
        .text(server.unwrap_or("none"))
        .show_apply_button(true)
        .build();
    entry.add_css_class("monospace-entry");
    let (weak, chain) = (row.downgrade(), chain.to_string());
    entry.connect_apply(move |entry| {
        if let Some(row) = weak.upgrade() {
            row.set_subtitle(&format!("{chain}, {}", entry.text()));
        }
    });
    row.add_row(&entry);
    row
}
