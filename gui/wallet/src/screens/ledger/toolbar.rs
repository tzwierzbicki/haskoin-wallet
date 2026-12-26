//! Network navigation and table controls shared by the read-only listings.

use super::{Unit, format, label};
use adw::prelude::*;

pub(super) enum Tab {
    Transactions,
    Coins,
}

pub(super) struct Toolbar {
    pub bar: gtk::Box,
    pub close: gtk::Button,
    pub details: gtk::Button,
    pub compact: gtk::ToggleButton,
}

impl Toolbar {
    pub fn new(network: &str, unit: Unit, tab: Tab, search: &gtk::SearchEntry) -> Self {
        let noun = match tab {
            Tab::Transactions => "transaction",
            Tab::Coins => "coin",
        };
        let close_name = format!("Close {noun} details");
        let close = gtk::Button::builder()
            .icon_name("window-close-symbolic")
            .tooltip_text(format!("{close_name} (Ctrl+I)"))
            .css_classes(["flat", "circular"])
            .valign(gtk::Align::Center)
            .build();
        close.update_property(&[gtk::accessible::Property::Label(&close_name)]);
        let details = gtk::Button::builder()
            .label("Details")
            .tooltip_text(format!("Show the selected {noun} (Ctrl+I)"))
            .css_classes(["ledger-details-button"])
            .valign(gtk::Align::Center)
            .build();
        let compact = gtk::ToggleButton::builder()
            .label("Compact")
            .tooltip_text("Fit more rows by reducing row height")
            .valign(gtk::Align::Center)
            .build();
        let bar = gtk::Box::new(gtk::Orientation::Horizontal, 10);
        bar.add_css_class("ledger-toolbar");
        let heading = gtk::Box::new(gtk::Orientation::Vertical, 3);
        heading.set_hexpand(true);
        let title = format!(
            "{} · Amounts in {}",
            format::network_name(network),
            format::unit_name(network, unit)
        );
        let caption = label(&title, "ledger-muted");
        caption.set_ellipsize(gtk::pango::EllipsizeMode::End);
        caption.set_tooltip_text(Some(&title));
        heading.append(&switcher(network, tab));
        heading.append(&caption);
        bar.append(&heading);
        bar.append(search);
        bar.append(&compact);
        bar.append(&details);
        Self {
            bar,
            close,
            details,
            compact,
        }
    }
}

// Activate a tab only after its complete read succeeds. A failed read
// leaves both the previous selection and its highlighted tab in place.
fn switcher(network: &str, tab: Tab) -> gtk::Box {
    let group = gtk::Box::new(gtk::Orientation::Horizontal, 4);
    group.add_css_class("network-tabs");
    for (name, current, action, target) in [
        (
            "Transactions",
            matches!(tab, Tab::Transactions),
            "win.network",
            network.to_variant(),
        ),
        (
            "Coins",
            matches!(tab, Tab::Coins),
            "win.coins",
            (network, "all").to_variant(),
        ),
    ] {
        let button = gtk::Button::with_label(name);
        button.add_css_class("flat");
        button.update_state(&[gtk::accessible::State::Selected(Some(current))]);
        if current {
            button.add_css_class("current");
            button.set_focusable(false);
        } else {
            button.set_action_target_value(Some(&target));
            button.set_action_name(Some(action));
        }
        group.append(&button);
    }
    group
}
