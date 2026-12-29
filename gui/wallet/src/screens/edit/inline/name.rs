//! The pencil replaces the heading until the user saves or cancels.

use super::{Inline, icon, tag, wrapped};
use crate::screens::edit::directory::{LABEL_RULES, valid_label};
use adw::prelude::*;
use gtk::{
    Orientation::{Horizontal, Vertical},
    glib,
};
use hw_client::{Edit, Record, check_tag};
use std::rc::Rc;

#[derive(Clone)]
pub(super) enum Name {
    Label(Record),
    Contact { network: String, address: String },
    Tag { color: Option<String> },
}

impl Name {
    fn hint(&self) -> &'static str {
        match self {
            Self::Label(Record::Transaction { .. }) => {
                "Applies across portfolios and networks. Leave blank to clear."
            }
            Self::Label(_) => "Leave blank to clear the label.",
            Self::Contact { .. } => "Changes only this contact. Leave blank to clear the label.",
            Self::Tag { .. } => "Renames this tag everywhere it is used.",
        }
    }

    fn edit(&self, original: &str, value: String) -> Edit {
        match self {
            Self::Label(record) => Edit::Label {
                record: record.clone(),
                label: value,
            },
            Self::Contact { network, address } => Edit::ContactLabel {
                network: network.clone(),
                address: address.clone(),
                label: value,
            },
            Self::Tag { .. } => Edit::RenameTag {
                tag: original.into(),
                name: value,
            },
        }
    }

    pub(super) fn pencil(
        self,
        edits: &Rc<Inline>,
        text: &str,
        heading: &gtk::Box,
        title: &gtk::Box,
    ) -> gtk::Button {
        let tooltip = match self {
            Self::Label(_) | Self::Contact { .. } => "Edit label",
            Self::Tag { .. } => "Rename tag",
        };
        let pencil = icon("document-edit-symbolic", tooltip);
        heading.append(&pencil);
        let text = text.to_owned();
        let name = self;
        pencil.connect_clicked(glib::clone!(
            #[weak]
            heading,
            #[weak]
            title,
            #[weak]
            edits,
            move |_| {
                edits.dismiss();
                let (form, input) = name.form(&edits, &text);
                heading.set_visible(false);
                title.append(&form);
                input.grab_focus();
            }
        ));
        pencil
    }

    fn form(&self, edits: &Rc<Inline>, text: &str) -> (gtk::Box, gtk::Entry) {
        let (caption, action) = match self {
            Self::Label(_) | Self::Contact { .. } => ("Label", "Save label"),
            Self::Tag { .. } => ("Tag name", "Save tag name"),
        };
        let input = gtk::Entry::builder()
            .text(text)
            .hexpand(true)
            .width_chars(6)
            .placeholder_text(caption)
            .build();
        input.update_property(&[gtk::accessible::Property::Label(caption)]);
        if let Self::Tag { color } = self {
            tag::entry_dot(&input, color.as_deref());
        }
        let save = icon("object-select-symbolic", action);
        save.add_css_class("suggested-action");
        save.remove_css_class("flat");
        save.set_sensitive(false);
        let note = wrapped(self.hint(), "inspector-note");
        let original = text.to_owned();
        let is_tag = matches!(self, Self::Tag { .. });
        let is_contact = matches!(self, Self::Contact { .. });
        let hint = self.hint();
        input.connect_changed(glib::clone!(
            #[weak]
            save,
            #[weak]
            note,
            move |entry| {
                let value = entry.text();
                if is_tag {
                    let valid = check_tag(&value).is_ok();
                    note.set_text(if valid {
                        hint
                    } else {
                        crate::screens::edit::TAG_RULES
                    });
                    save.set_sensitive(valid && !value.eq_ignore_ascii_case(&original));
                } else if is_contact && !valid_label(&value) {
                    note.set_text(LABEL_RULES);
                    save.set_sensitive(false);
                } else {
                    note.set_text(hint);
                    save.set_sensitive(value.as_str() != original);
                }
            }
        ));
        input.connect_activate(glib::clone!(
            #[weak]
            save,
            move |_| save.emit_clicked()
        ));
        let name = self.clone();
        let text = text.to_owned();
        save.connect_clicked(glib::clone!(
            #[weak]
            edits,
            #[weak]
            input,
            move |button| edits.submit(button, name.edit(&text, input.text().into()))
        ));
        let row = gtk::Box::new(Horizontal, 4);
        row.append(&input);
        row.append(&save);
        row.append(&edits.cancel_button());
        let form = gtk::Box::new(Vertical, 5);
        form.append(&row);
        form.append(&note);
        (form, input)
    }
}
