//! Keep the record and its available edits together when the selection changes.
//! Only the record scrolls. Copy and navigation stay beside their targets.

use super::{super::edit_button, label};
use adw::prelude::*;
use gtk::Orientation::{Horizontal, Vertical};

pub struct Details {
    pub(super) body: gtk::Box,
    pub(super) edit: Option<(&'static str, &'static str)>,
}

impl Details {
    pub(super) fn without_footer(body: gtk::Box) -> Self {
        Self { body, edit: None }
    }
}

pub(super) struct Content {
    scroll: gtk::ScrolledWindow,
    footer: gtk::Box,
}

impl Content {
    pub(super) fn show(&self, details: Details) {
        self.scroll.set_child(Some(&details.body));
        self.scroll.vadjustment().set_value(0.);
        self.scroll.hadjustment().set_value(0.);

        if let Some(old) = self.footer.first_child() {
            self.footer.remove(&old);
        }
        self.footer.set_visible(details.edit.is_some());
        if let Some((label, edit)) = details.edit {
            self.footer.append(&edit_button(label, edit));
        }
    }
}

pub(super) fn panel(
    title: &str,
    close: &gtk::Button,
    tabs: Option<&adw::ToggleGroup>,
) -> (gtk::Box, Content) {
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
    let footer = gtk::Box::new(Vertical, 8);
    footer.add_css_class("inspector-actions");
    inspector.append(&footer);
    (inspector, Content { scroll, footer })
}
