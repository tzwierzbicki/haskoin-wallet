//! The address book: a contact names an address of someone else, on a
//! network, with tags that sort the payments to it.

use std::rc::Rc;

use adw::prelude::*;

use super::widgets::{self, button, column, copy_button, group, tag_pills};
use super::{App, Page};
use crate::format;
use crate::model::{Contact, Network};

pub fn page(app: &Rc<App>) -> adw::NavigationPage {
    let column = column();
    let contacts = app.data().contacts.clone();
    for network in Network::ALL {
        let of_network: Vec<&Contact> = contacts.iter().filter(|c| c.network == network).collect();
        if of_network.is_empty() {
            continue;
        }
        let group = group(network.name());
        for contact in of_network {
            group.add(&contact_row(app, contact));
        }
        column.append(&group);
    }
    let frame = widgets::page("Contacts", &column);
    let add = gtk::Button::from_icon_name("list-add-symbolic");
    add.set_tooltip_text(Some("New Contact"));
    let weak = Rc::downgrade(app);
    add.connect_clicked(move |_| {
        if let Some(app) = weak.upgrade() {
            new_contact(&app);
        }
    });
    frame.header.pack_end(&add);
    frame.page
}

fn contact_row(app: &Rc<App>, contact: &Contact) -> adw::ActionRow {
    let row = adw::ActionRow::builder()
        .title(&contact.name)
        .subtitle(format::address_groups(&contact.address))
        .use_markup(false)
        .subtitle_selectable(true)
        .build();
    row.add_css_class("contact-row");
    row.add_prefix(&adw::Avatar::new(40, Some(&contact.name), true));
    if !contact.tags.is_empty() {
        row.add_suffix(&tag_pills(app, &contact.tags));
    }
    row.add_suffix(&copy_button(app, &contact.address, "address"));
    row
}

/// A dialog for a name, an address, its network and a tag
pub fn new_contact(app: &Rc<App>) {
    let name = adw::EntryRow::builder().title("Name").build();
    let address = adw::EntryRow::builder().title("Address").build();
    address.add_css_class("monospace-entry");
    let networks: Vec<&str> = Network::ALL.iter().map(|n| n.name()).collect();
    let network = adw::ComboRow::builder()
        .title("Network")
        .model(&gtk::StringList::new(&networks))
        .build();
    let tag_names: Vec<String> = app.data().tags.iter().map(|t| t.name.clone()).collect();
    let mut options = vec!["none"];
    options.extend(tag_names.iter().map(String::as_str));
    let tag = adw::ComboRow::builder()
        .title("Tag")
        .model(&gtk::StringList::new(&options))
        .build();
    let fields = group("");
    fields.add(&name);
    fields.add(&address);
    fields.add(&network);
    fields.add(&tag);

    let add = button("Add", &["suggested-action"]);
    add.set_sensitive(false);
    let content = widgets::vbox(18);
    content.set_margin_top(12);
    content.set_margin_bottom(24);
    content.set_margin_start(24);
    content.set_margin_end(24);
    content.append(&fields);
    let header = adw::HeaderBar::new();
    header.pack_end(&add);
    let view = adw::ToolbarView::new();
    view.add_top_bar(&header);
    view.set_content(Some(&content));
    let dialog = adw::Dialog::builder()
        .title("New Contact")
        .content_width(460)
        .child(&view)
        .build();

    let ready = {
        let (name, address, add) = (name.clone(), address.clone(), add.clone());
        move || {
            add.set_sensitive(!name.text().trim().is_empty() && !address.text().trim().is_empty())
        }
    };
    let ready = Rc::new(ready);
    let again = ready.clone();
    name.connect_changed(move |_| again());
    address.connect_changed(move |_| ready());

    let (weak, dialog_weak) = (Rc::downgrade(app), dialog.downgrade());
    add.connect_clicked(move |_| {
        let Some(app) = weak.upgrade() else { return };
        let contact = Contact {
            name: name.text().trim().to_string(),
            address: address.text().trim().to_string(),
            network: Network::ALL[network.selected() as usize],
            tags: (tag.selected() as usize)
                .checked_sub(1)
                .and_then(|i| tag_names.get(i))
                .cloned()
                .into_iter()
                .collect(),
        };
        let title = format!("{} is a contact", contact.name);
        app.update(|data| data.contacts.push(contact));
        if let Some(dialog) = dialog_weak.upgrade() {
            dialog.close();
        }
        app.show(Page::Contacts);
        app.toast(&title);
    });
    dialog.present(Some(&app.window));
}
