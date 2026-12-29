//! One editable name, with a menu for browsing the shared tag directory.
//! Picking a row only fills the entry. The form still owns the single write.

use super::{Form, wrapped};
use crate::screens::ledger::tag;
use adw::prelude::*;
use gtk::{
    Orientation::{Horizontal, Vertical},
    gio, glib,
};
use hw_client::{Client, Tag, TagUsage};
use std::{collections::BTreeMap, rc::Rc};

pub(super) struct Picker {
    entry: gtk::Entry,
    menu: gtk::MenuButton,
    assigned: Vec<Tag>,
}

impl Form {
    pub(super) fn require_new_tag(&self, entry: &gtk::Entry, tags: &[Tag]) {
        let warning = wrapped("This tag is already attached.", "subtle");
        warning.set_visible(false);
        self.fields.append(&warning);
        self.submit.set_sensitive(false);
        let tags = tags.to_vec();
        entry.connect_changed(glib::clone!(
            #[weak(rename_to = submit)]
            self.submit,
            move |entry| {
                let name = entry.text();
                let duplicate = tags.iter().any(|t| t.name.eq_ignore_ascii_case(&name));
                warning.set_visible(duplicate);
                submit.set_sensitive(!name.is_empty() && !duplicate);
            }
        ));
    }

    pub(super) fn tag_field(&self, title: &str, entry: &gtk::Entry, assigned: &[Tag]) -> Picker {
        entry.set_placeholder_text(Some("Choose or type a tag"));
        entry.set_hexpand(true);
        entry.update_property(&[gtk::accessible::Property::Label(title)]);
        let menu = gtk::MenuButton::builder()
            .icon_name("pan-down-symbolic")
            .tooltip_text("Choose an existing tag")
            .sensitive(false)
            .build();
        menu.update_property(&[gtk::accessible::Property::Label("Choose an existing tag")]);
        let field = gtk::Box::new(Horizontal, 0);
        field.add_css_class("linked");
        field.append(entry);
        field.append(&menu);
        self.field(title, &field);
        Picker {
            entry: entry.clone(),
            menu,
            assigned: assigned.to_vec(),
        }
    }
}

impl Picker {
    pub(super) fn load(self, client: Client) {
        glib::spawn_future_local(async move {
            match gio::spawn_blocking(move || client.tags()).await {
                Ok(Ok(tags)) => self.populate(&tags),
                _ => {
                    self.menu
                        .set_tooltip_text(Some("Could not load tags. Type a tag name."));
                    self.entry.set_placeholder_text(Some("Type a tag name"));
                }
            }
        });
    }

    pub(super) fn choices(&self, tags: &[TagUsage]) -> tag::Colors {
        let mut colors: BTreeMap<_, _> = tags
            .iter()
            .map(|t| (t.name.clone(), t.color.clone()))
            .collect();
        for assigned in &self.assigned {
            colors.remove(&assigned.name);
        }
        let colors = Rc::new(colors);
        if colors.is_empty() {
            self.menu.set_visible(false);
            self.entry.set_placeholder_text(Some("Type a new tag"));
        } else {
            self.menu
                .set_popover(Some(&popover(&self.entry, colors.clone())));
            self.menu.set_sensitive(true);
        }
        colors
    }

    pub(super) fn populate(self, tags: &[TagUsage]) {
        let colors = self.choices(tags);
        // The user may have finished typing while the directory was loading.
        let preview = move |entry: &gtk::Entry| {
            let name = entry.text().to_ascii_lowercase();
            let color = colors
                .get(&name)
                .or_else(|| {
                    self.assigned
                        .iter()
                        .find(|t| t.name == name)
                        .map(|t| &t.color)
                })
                .and_then(Option::as_deref);
            tag::entry_dot(entry, color);
        };
        preview(&self.entry);
        self.entry.connect_changed(preview);
    }
}

fn popover(entry: &gtk::Entry, colors: tag::Colors) -> gtk::Popover {
    let names = gtk::StringList::new(&colors.keys().map(String::as_str).collect::<Vec<_>>());
    let filter = gtk::StringFilter::new(Some(gtk::StringObject::this_expression("string")));
    let filtered = gtk::FilterListModel::new(Some(names), Some(filter.clone()));
    let selection = gtk::SingleSelection::new(Some(filtered.clone()));
    let factory = tag::string_factory(None, colors, 36);
    let list = gtk::ListView::new(Some(selection.clone()), Some(factory));
    list.set_single_click_activate(true);
    list.add_css_class("navigation-sidebar");
    let body = gtk::Box::new(Vertical, 6);
    let popover = gtk::Popover::builder().child(&body).build();
    let scroll = gtk::ScrolledWindow::builder()
        .width_request(290)
        .hscrollbar_policy(gtk::PolicyType::Never)
        .propagate_natural_height(true)
        .max_content_height(210)
        .child(&list)
        .build();
    if filtered.n_items() > 10 {
        add_search(&body, &popover, &list, &selection, &filter);
    }
    body.append(&scroll);
    list.connect_activate(glib::clone!(
        #[weak]
        entry,
        #[weak]
        popover,
        move |_, position| {
            if let Some(item) = filtered.item(position).and_downcast::<gtk::StringObject>() {
                entry.set_text(&item.string());
                popover.popdown();
                entry.grab_focus();
            }
        }
    ));
    popover
}

fn add_search(
    body: &gtk::Box,
    popover: &gtk::Popover,
    list: &gtk::ListView,
    selection: &gtk::SingleSelection,
    filter: &gtk::StringFilter,
) {
    let search = gtk::SearchEntry::builder()
        .placeholder_text("Search tags")
        .build();
    let empty = wrapped("No matching tags", "subtle");
    empty.set_visible(false);
    search.connect_changed(glib::clone!(
        #[weak]
        empty,
        #[weak]
        selection,
        #[weak]
        filter,
        move |search| {
            filter.set_search(Some(&search.text()));
            empty.set_visible(selection.n_items() == 0);
        }
    ));
    search.connect_activate(glib::clone!(
        #[weak]
        list,
        #[weak]
        selection,
        move |_| {
            if selection.selected() != gtk::INVALID_LIST_POSITION {
                list.emit_by_name::<()>("activate", &[&selection.selected()]);
            }
        }
    ));
    body.append(&search);
    body.append(&empty);
    popover.connect_show(move |_| search.set_text(""));
}
