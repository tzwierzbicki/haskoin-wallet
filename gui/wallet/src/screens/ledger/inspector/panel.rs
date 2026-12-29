//! Keep the record and its available edits together when the selection changes.
//! Only the record scrolls. Copy and navigation stay beside their targets.

use super::{super::edit_button, label};
use adw::prelude::*;
use gtk::Orientation::{Horizontal, Vertical};

pub struct Details {
    pub(super) body: gtk::Box,
    pub(super) edits: Vec<(&'static str, &'static str)>,
}

impl Details {
    pub(super) fn read_only(body: gtk::Box) -> Self {
        Self {
            body,
            edits: Vec::new(),
        }
    }

    pub(super) fn label_and_tags(body: gtk::Box, can_label: bool, has_tags: bool) -> Self {
        let mut edits = Vec::new();
        if can_label {
            edits.push(("Edit label", "label"));
        }
        edits.push(("Add tag", "tag"));
        if has_tags {
            edits.push(("Remove tag", "untag"));
        }
        Self { body, edits }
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

        while let Some(row) = self.footer.first_child() {
            self.footer.remove(&row);
        }
        self.footer.set_visible(!details.edits.is_empty());
        // Leave space for the QR code. Four actions need two aligned pairs.
        let columns = if details.edits.len() > 3 { 2 } else { 3 };
        for edits in details.edits.chunks(columns) {
            let row = gtk::Box::new(Horizontal, 8);
            row.set_homogeneous(edits.len() == 2);
            for &(label, edit) in edits {
                let button = edit_button(label, edit);
                button.set_hexpand(true);
                row.append(&button);
            }
            self.footer.append(&row);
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
