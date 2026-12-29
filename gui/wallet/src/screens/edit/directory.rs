//! Contacts and tag settings belong to the whole database. Never use
//! `label` or `tag ADDRESS` for a contact. A wallet may now hold it.

use super::{Form, selected, wrapped};
use crate::{
    format::network_name,
    screens::{label, ledger::tag},
};
use adw::prelude::*;
use gtk::glib::{self, Unichar, UnicodeType};
use hw_client::{ContactEntry, Edit, TagUsage};

const COLOURS: [&str; 7] = ["None", "Red", "Green", "Yellow", "Blue", "Magenta", "Cyan"];

impl Form {
    pub fn new_contact(networks: &[String]) -> Option<Self> {
        if networks.is_empty() {
            return None;
        }
        let names: Vec<_> = networks.iter().map(|n| network_name(n)).collect();
        let network = gtk::DropDown::from_strings(&names);
        let address = gtk::Entry::new();
        let label = gtk::Entry::new();
        let tag = gtk::Entry::new();
        let mut form = Self::new("New contact", "Add contact", {
            let networks = networks.to_owned();
            let choice = network.clone();
            let address = address.clone();
            let label = label.clone();
            let tag = tag.clone();
            move || Edit::NewContact {
                network: networks[choice.selected() as usize].clone(),
                address: address.text().into(),
                label: label.text().into(),
                tag: (!tag.text().is_empty()).then(|| tag.text().into()),
            }
        });
        form.field("Network", &network);
        form.field("Address", &address);
        form.field("Label (optional)", &label);
        form.picker = Some(form.tag_field("Tag (optional)", &tag, &[]));
        // newcontact parses its label before it can return a JSON refusal.
        // Catch invisible formatting characters here while the text is editable.
        let warning = wrapped(
            "Remove hidden characters or spaces at either end of the label.",
            "error",
        );
        warning.set_visible(false);
        form.fields.append(&warning);
        form.submit.set_sensitive(false);
        for field in [&address, &label] {
            field.connect_changed(glib::clone!(
                #[weak]
                address,
                #[weak]
                label,
                #[weak]
                warning,
                #[weak(rename_to = submit)]
                form.submit,
                move |_| {
                    let valid = valid_label(&label.text());
                    warning.set_visible(!valid);
                    submit.set_sensitive(valid && !address.text().is_empty());
                }
            ));
        }
        Some(form)
    }

    pub fn delete_contact(contact: &ContactEntry) -> Self {
        let edit = Edit::DeleteContact {
            network: contact.network.clone(),
            address: contact.address.clone(),
        };
        let form = Self::new("Delete contact?", "Delete contact", move || edit);
        form.destructive();
        if !contact.label.is_empty() {
            form.fields.append(&wrapped(&contact.label, "title-3"));
        }
        form.fields
            .append(&wrapped(network_name(&contact.network), "heading"));
        form.identifier(&contact.address);
        form.note("Remove this address and its contact tags from the shared address book.");
        if let Some(holder) = &contact.own_address {
            form.note(&format!(
                "wallet{}  ·  portfolio{} also holds this address. The wallet address will stay.",
                holder.wallet, holder.portfolio
            ));
        }
        form
    }

    pub fn tag(action: &str, selected: Option<&TagUsage>, tags: &[TagUsage]) -> Option<Self> {
        if action == "new-tag" {
            return Some(Self::colour(None, tags));
        }
        let row = selected?;
        let tag = row.name.clone();
        let form = match action {
            "color-tag" => Self::colour(Some(row), tags),
            "rename-tag" => {
                let name = gtk::Entry::new();
                tag::entry_dot(&name, row.color.as_deref());
                let input = name.clone();
                let form = Self::new("Rename tag", "Rename", move || Edit::RenameTag {
                    tag,
                    name: input.text().into(),
                });
                form.field("New name", &name);
                form.require(&name);
                form
            }
            "delete-tag" => {
                let form = Self::new("Delete tag?", "Delete tag", move || Edit::DeleteTag { tag });
                form.destructive();
                form.note("Remove this tag from every address, contact and transaction. This also removes any coin locks imposed by the tag.");
                form
            }
            "lock-tag" if !row.locks_coins => {
                let form = Self::new("Lock coins?", "Lock coins", move || Edit::TagLock {
                    tag,
                    locked: true,
                });
                form.note("Lock current and future coins at every address with this tag. This can prevent signing or sending pending payments. It cannot stop a payment already sent.");
                form
            }
            "unlock-tag" if row.locks_coins => {
                let form = Self::new("Unlock coins?", "Unlock coins", move || Edit::TagLock {
                    tag,
                    locked: false,
                });
                form.note(
                    "Stop locking coins at every address with this tag. Other locks still apply.",
                );
                form
            }
            _ => return None,
        };
        form.fields.prepend(&wrapped(
            &format!(
                "Addresses {}  ·  Contacts {}  ·  Transactions {}",
                row.addresses, row.contacts, row.txs
            ),
            "subtle",
        ));
        let heading = wrapped("", "title-3");
        heading.set_markup(&tag::name(&row.name, row.color.as_deref()));
        form.fields.prepend(&heading);
        Some(form)
    }

    fn colour(existing: Option<&TagUsage>, tags: &[TagUsage]) -> Self {
        let title = if existing.is_some() {
            "Set colour"
        } else {
            "Set up tag"
        };
        let name = gtk::Entry::new();
        let colour = gtk::DropDown::from_strings(&COLOURS);
        colour.set_factory(Some(&colour_factory(None)));
        colour.set_list_factory(Some(&colour_factory(Some(&colour))));
        if let Some(tag) = existing {
            name.set_text(&tag.name);
            colour.set_selected(colour_index(tag.color.as_deref()));
        }
        let form = Self::new(title, "Save", {
            let choice = colour.clone();
            let name = name.clone();
            move || Edit::TagColor {
                tag: name.text().into(),
                color: (choice.selected() != 0).then(|| selected(&choice).to_ascii_lowercase()),
            }
        });
        if existing.is_none() {
            let choices = form.tag_field("Tag name", &name, &[]).choices(tags);
            follow_name(&name, &colour, choices);
            form.require(&name);
            form.note("An existing tag will take the selected colour. None removes its colour.");
        }
        form.field("Colour", &colour);
        form
    }
}

fn colour_index(color: Option<&str>) -> u32 {
    COLOURS
        .iter()
        .position(|c| color.is_some_and(|v| c.eq_ignore_ascii_case(v)))
        .unwrap_or(0) as u32
}

// Keep the user's choice for a new name when they browse existing tags.
fn follow_name(name: &gtk::Entry, colour: &gtk::DropDown, choices: tag::Colors) {
    colour.connect_selected_notify(glib::clone!(
        #[weak]
        name,
        move |colour| tag::entry_dot(&name, Some(&selected(colour).to_ascii_lowercase()))
    ));
    let new_colour = std::cell::Cell::new(0);
    let existing = std::cell::Cell::new(false);
    name.connect_changed(glib::clone!(
        #[weak]
        colour,
        move |entry| {
            let choice = choices.get(&entry.text().to_ascii_lowercase());
            if !existing.replace(choice.is_some()) {
                new_colour.set(colour.selected());
            }
            colour.set_selected(choice.map_or(new_colour.get(), |c| colour_index(c.as_deref())));
        }
    ));
}

// Keep the model as plain names so the decoration never enters a command.
fn colour_factory(menu: Option<&gtk::DropDown>) -> gtk::SignalListItemFactory {
    let menu = menu.map(|picker| picker.downgrade());
    let factory = gtk::SignalListItemFactory::new();
    factory.connect_bind(move |_, object| {
        let item = object.downcast_ref::<gtk::ListItem>().expect("colour item");
        let name = item
            .item()
            .and_downcast::<gtk::StringObject>()
            .expect("colour name")
            .string();
        let row = gtk::Box::new(gtk::Orientation::Horizontal, 10);
        let dot =
            tag::dot(Some(&name.to_ascii_lowercase())).unwrap_or_else(|| label("○", "subtle"));
        dot.add_css_class("tag-swatch");
        row.append(&dot);
        row.append(&gtk::Label::new(Some(&name)));
        if let Some(picker) = menu.as_ref().and_then(|weak| weak.upgrade()) {
            let check = gtk::Image::from_icon_name("object-select-symbolic");
            check.set_hexpand(true);
            check.set_halign(gtk::Align::End);
            // The popup's highlighted row may differ from the saved choice.
            let position = item.position();
            picker
                .bind_property("selected", &check, "visible")
                .transform_to(move |_, index: u32| Some(index == position))
                .sync_create()
                .build();
            row.append(&check);
        }
        item.set_child(Some(&row));
    });
    factory
}

// hw allows both joiners in ordinary text. See checkTypedText and isHidden.
fn valid_label(text: &str) -> bool {
    text.trim() == text
        && text.chars().all(|c| match c.unicode_type() {
            UnicodeType::Format => matches!(c, '\u{200c}' | '\u{200d}'),
            UnicodeType::Control | UnicodeType::LineSeparator | UnicodeType::ParagraphSeparator => {
                false
            }
            _ => true,
        })
}
