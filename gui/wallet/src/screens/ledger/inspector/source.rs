//! Related tags are read-only here. Follow the source to edit the right record.

use super::{super::tag, label, tag_section};
use crate::screens::edit::Inline;
use adw::prelude::*;
use hw_client::{Tag, Transaction};

pub(super) fn transaction(row: &gtk::Box, tx: &Transaction, edits: &Inline) {
    for (address, contact) in &tx.contacts {
        if !contact.tags.is_empty() {
            row.append(&Source::Contact.row(edits, address, &contact.tags));
        }
    }
    for (address, tags) in &tx.address_tags {
        if !tags.is_empty() {
            let own = tx.own_inputs.contains_key(address) || tx.own_outputs.contains_key(address);
            row.append(&Source::Address { own }.row(edits, address, tags));
        }
    }
}

pub(super) fn coin(edits: &Inline, address: &str, tags: &[Tag]) -> gtk::Box {
    tag_section(&Source::Coin.row(edits, address, tags))
}

enum Source {
    Contact,
    Address { own: bool },
    Coin,
}

impl Source {
    fn row(&self, edits: &Inline, address: &str, tags: &[Tag]) -> gtk::Box {
        let (caption, action) = match self {
            Self::Contact => ("Contact", Some("win.view-contact")),
            Self::Address { own } => ("Address", own.then_some("win.view-address")),
            Self::Coin => ("Address tags", Some("win.view-address")),
        };
        let row = gtk::Box::new(gtk::Orientation::Horizontal, 8);
        let title = label(caption, "inspector-key");
        if let Some(action) = action {
            let content = gtk::Box::new(gtk::Orientation::Horizontal, 2);
            content.append(&title);
            content.append(&gtk::Image::from_icon_name("go-next-symbolic"));
            let hint = format!(
                "View {} · {address}",
                if matches!(self, Self::Contact) {
                    "contact"
                } else {
                    "address"
                }
            );
            let link = gtk::Button::builder()
                .child(&content)
                .action_name(action)
                .action_target(&(edits.network.as_str(), address).to_variant())
                .tooltip_text(&hint)
                .valign(gtk::Align::Start)
                .css_classes(["flat", "tag-source"])
                .build();
            link.update_property(&[gtk::accessible::Property::Label(&hint)]);
            row.append(&link);
        } else {
            title.set_tooltip_text(Some(address));
            row.append(&title);
        }
        let list = super::tag_list();
        list.set_hexpand(true);
        list.set_valign(gtk::Align::Center);
        for item in tags {
            let chip = tag::chip(item);
            if !matches!(self, Self::Contact) && edits.locks_coins(&item.name) {
                chip.append(&tag::lock_icon(true));
            }
            list.append(&chip);
        }
        row.append(&list);
        row
    }
}
