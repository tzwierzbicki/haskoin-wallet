//! One editor per register. Replacing the selection also replaces the draft.
//! The window supplies the scoped write callback, never an exported save action.

mod name;
mod settings;

use super::{suggestions::Suggestions, wrapped};
use crate::{screens::ledger::tag, state::TagLocks};
use adw::prelude::*;
use gtk::{
    Orientation::{Horizontal, Vertical},
    gio, glib,
};
use hw_client::{Client, Coin, Edit, Record, Tag, TagUsage};
use name::Name;
use settings::Settings;
use std::{
    cell::{Cell, OnceCell, RefCell},
    rc::Rc,
};

struct Handler {
    client: Client,
    save: Box<dyn Fn(Edit)>,
}

#[derive(Default)]
pub struct Inline {
    pub network: String,
    locks: TagLocks,
    handler: OnceCell<Handler>,
    enabled: Cell<bool>,
    current: RefCell<Option<Fields>>,
}

impl Inline {
    pub fn new(network: &str, locks: TagLocks) -> Rc<Self> {
        Rc::new(Self {
            network: network.into(),
            locks,
            ..Self::default()
        })
    }

    pub fn connect(&self, client: Client, save: impl Fn(Edit) + 'static) {
        self.handler
            .set(Handler {
                client,
                save: Box::new(save),
            })
            .ok()
            .expect("new register");
    }

    pub fn set_enabled(&self, enabled: bool) {
        self.enabled.set(enabled);
        if let Some(fields) = self.current.borrow().as_ref() {
            fields.set_enabled(enabled);
        }
    }

    pub fn cancel(&self) -> bool {
        if let Some(button) = self.dismiss() {
            button.grab_focus();
            return true;
        }
        false
    }

    fn dismiss(&self) -> Option<gtk::Widget> {
        self.current.borrow().as_ref()?.cancel()
    }

    fn cancel_button(self: &Rc<Self>) -> gtk::Button {
        let cancel = icon("window-close-symbolic", "Cancel");
        cancel.connect_clicked(glib::clone!(
            #[weak(rename_to = edits)]
            self,
            move |_| {
                edits.cancel();
            }
        ));
        cancel
    }

    pub fn clear(&self) {
        self.current.take();
    }

    pub fn locks_coins(&self, name: &str) -> bool {
        self.locks.get(name) == Some(true)
    }

    pub fn fields(
        self: &Rc<Self>,
        record: Record,
        title: &gtk::Label,
        label: Option<&str>,
        tags: &[Tag],
    ) -> (gtk::Box, gtk::Box) {
        let chips = Rc::new(TagFields::new(record.clone()));
        chips.add_tags(self, tags);
        let controls = chips.tags.clone();
        let name = label.map(|text| (text, Name::Label(record)));
        (self.install(title, name, Controls::Tags(chips)), controls)
    }

    pub fn tag_settings(self: &Rc<Self>, title: &gtk::Box, tag: &TagUsage) -> (gtk::Box, gtk::Box) {
        let name = Name::Tag {
            color: tag.color.clone(),
        };
        let settings = Settings::tag(self, tag);
        let body = settings.body.clone();
        (
            self.install(title, Some((&tag.name, name)), Controls::Settings(settings)),
            body,
        )
    }

    pub fn coin_lock(self: &Rc<Self>, coin: &Coin) -> Option<gtk::Box> {
        self.clear();
        let settings = Settings::coin(self, coin)?;
        let body = settings.body.clone();
        self.set_fields(Fields {
            name: None,
            controls: Controls::Settings(settings),
        });
        Some(body)
    }

    fn install(
        self: &Rc<Self>,
        title: &impl IsA<gtk::Widget>,
        name: Option<(&str, Name)>,
        controls: Controls,
    ) -> gtk::Box {
        let heading = gtk::Box::new(Horizontal, 6);
        title.set_hexpand(true);
        heading.append(title);
        let title = gtk::Box::new(Vertical, 0);
        title.append(&heading);
        let name = name.map(|(text, name)| {
            let pencil = name.pencil(self, text, &heading, &title);
            // Saving a second field would refresh the register and lose the draft.
            heading
                .bind_property("visible", controls.body(), "sensitive")
                .sync_create()
                .build();
            if let Controls::Tags(tags) = &controls {
                tags.add
                    .bind_property("visible", &pencil, "sensitive")
                    .sync_create()
                    .build();
            }
            Heading {
                title: title.clone(),
                heading,
                pencil,
            }
        });
        self.set_fields(Fields { name, controls });
        title
    }

    fn set_fields(&self, fields: Fields) {
        fields.set_enabled(self.enabled.get());
        self.current.replace(Some(fields));
    }

    fn submit(&self, source: &gtk::Button, edit: Edit) {
        if self.enabled.get()
            && source.is_mapped()
            && source.is_sensitive()
            && let Some(handler) = self.handler.get()
        {
            (handler.save)(edit);
        }
    }
}

enum Controls {
    Tags(Rc<TagFields>),
    Settings(Settings),
}

impl Controls {
    fn body(&self) -> &gtk::Box {
        match self {
            Self::Tags(tags) => &tags.tags,
            Self::Settings(settings) => &settings.body,
        }
    }
}

struct Heading {
    title: gtk::Box,
    heading: gtk::Box,
    pencil: gtk::Button,
}

struct Fields {
    name: Option<Heading>,
    controls: Controls,
}

impl Fields {
    fn set_enabled(&self, enabled: bool) {
        if !enabled {
            self.cancel();
        }
        if let Some(name) = &self.name {
            let editing_tag = matches!(&self.controls, Controls::Tags(tags) if tags.chips.next_sibling().is_some());
            name.pencil.set_sensitive(enabled && !editing_tag);
        }
        self.controls.body().set_sensitive(
            enabled
                && self
                    .name
                    .as_ref()
                    .is_none_or(|name| name.heading.next_sibling().is_none()),
        );
    }

    fn cancel(&self) -> Option<gtk::Widget> {
        if let Some(name) = &self.name
            && let Some(editor) = name.heading.next_sibling()
        {
            name.heading.set_visible(true);
            // Keep a focus target while GTK lays out the collapsed inspector.
            if editor.focus_child().is_some() {
                name.pencil.grab_focus();
            }
            name.title.remove(&editor);
            return Some(name.pencil.clone().upcast());
        }
        match &self.controls {
            Controls::Tags(tags) => tags.cancel().map(Cast::upcast),
            Controls::Settings(settings) => settings.cancel(),
        }
    }
}

struct TagFields {
    record: Record,
    tags: gtk::Box,
    chips: adw::WrapBox,
    add: gtk::Button,
    checking: Cell<Option<glib::JoinHandle<()>>>,
}

impl TagFields {
    fn new(record: Record) -> Self {
        let tags = gtk::Box::new(Vertical, 7);
        let chips = adw::WrapBox::builder()
            .child_spacing(6)
            .line_spacing(5)
            .build();
        tags.append(&chips);
        let add = gtk::Button::builder()
            .child(
                &adw::ButtonContent::builder()
                    .icon_name("list-add-symbolic")
                    .label("Add tag")
                    .build(),
            )
            .tooltip_text("Add tag")
            .css_classes(["flat", "add-tag"])
            .build();
        Self {
            record,
            tags,
            chips,
            add,
            checking: Cell::default(),
        }
    }

    fn is_address(&self) -> bool {
        matches!(self.record, Record::Address { .. })
    }

    fn cancel(&self) -> Option<gtk::Button> {
        if let Some(check) = self.checking.take() {
            check.abort();
            self.chips.set_sensitive(true);
        } else if let Some(editor) = self.chips.next_sibling() {
            self.add.set_visible(true);
            self.chips.set_sensitive(true);
            if editor.focus_child().is_some() {
                self.add.grab_focus();
            }
            self.tags.remove(&editor);
        } else {
            return None;
        }
        Some(self.add.clone())
    }

    fn add_tags(self: &Rc<Self>, edits: &Rc<Inline>, tags: &[Tag]) {
        for tag in tags {
            self.chips.append(&self.chip(edits, tag));
        }
        self.chips.append(&self.add);
        let assigned = tags.to_owned();
        self.add.connect_clicked(glib::clone!(
            #[weak(rename_to = fields)]
            self,
            #[weak]
            edits,
            move |button| {
                if !button.is_sensitive() || !button.is_mapped() {
                    return;
                }
                let Some(handler) = edits.handler.get() else {
                    return;
                };
                edits.dismiss();
                let suggestions = Suggestions::new(&assigned, fields.is_address());
                let entry = &suggestions.entry;
                suggestions.submit.connect_clicked(glib::clone!(
                    #[weak]
                    entry,
                    #[weak]
                    fields,
                    #[weak]
                    edits,
                    move |button| edits.submit(
                        button,
                        Edit::Tag {
                            record: fields.record.clone(),
                            tag: entry.text().into(),
                            add: true
                        }
                    )
                ));
                let caption = match fields.record {
                    Record::Address { .. } => "Address tag",
                    Record::Contact { .. } => "Contact tag",
                    Record::Transaction { .. } => "Transaction tag · All portfolios",
                };
                let form = fields.tag_form(&edits, caption);
                form.append(&suggestions.body);
                entry.grab_focus();
                let client = handler.client.clone();
                glib::spawn_future_local(async move {
                    let result = gio::spawn_blocking(move || client.tags()).await;
                    if suggestions.body.root().is_none() {
                        return;
                    }
                    match result {
                        Ok(Ok(tags)) => suggestions.populate(&tags),
                        _ => suggestions.failed(),
                    }
                    reveal(&form);
                });
            }
        ));
    }

    fn tag_form(&self, edits: &Rc<Inline>, caption: &str) -> gtk::Box {
        let form = gtk::Box::new(Vertical, 5);
        let row = gtk::Box::new(Horizontal, 5);
        let heading = wrapped(caption, "inspector-key");
        heading.set_hexpand(true);
        row.append(&heading);
        row.append(&edits.cancel_button());
        form.append(&row);
        self.add.set_visible(false);
        self.chips.set_sensitive(false);
        self.tags.append(&form);
        reveal(&form);
        form
    }

    fn chip(self: &Rc<Self>, edits: &Rc<Inline>, tag: &Tag) -> gtk::Box {
        let chip = tag::chip(tag);
        chip.add_css_class("editable-tag");
        let lock = self.is_address().then(|| {
            let lock = tag::lock_icon(edits.locks_coins(&tag.name));
            chip.append(&lock);
            lock
        });
        let remove = icon("window-close-symbolic", &format!("Remove tag {}", tag.name));
        let name = tag::name(&tag.name, tag.color.as_deref());
        remove.set_tooltip_markup(Some(&format!("Remove tag {name}")));
        let tag = tag.clone();
        remove.connect_clicked(glib::clone!(
            #[weak(rename_to = fields)]
            self,
            #[weak]
            edits,
            move |button| {
                if !button.is_sensitive() || !button.is_mapped() {
                    return;
                }
                edits.dismiss();
                if let Some(lock) = &lock {
                    fields.check_removal(&edits, button, lock, tag.clone());
                } else {
                    edits.submit(button, fields.removal(&tag));
                }
            }
        ));
        chip.append(&remove);
        chip
    }

    fn removal(&self, tag: &Tag) -> Edit {
        Edit::Tag {
            record: self.record.clone(),
            tag: tag.name.clone(),
            add: false,
        }
    }

    // Another command may have changed a tag's lock since the page
    // loaded. A late read must never submit after cancellation or navigation.
    fn check_removal(
        self: &Rc<Self>,
        edits: &Rc<Inline>,
        button: &gtk::Button,
        lock: &gtk::Image,
        tag: Tag,
    ) {
        let Some(handler) = edits.handler.get() else {
            return;
        };
        let client = handler.client.clone();
        self.chips.set_sensitive(false);
        let fields = Rc::downgrade(self);
        let edits = Rc::downgrade(edits);
        let button = button.clone();
        let lock = lock.clone();
        let check = glib::spawn_future_local(async move {
            let locks = gio::spawn_blocking(move || TagLocks::read(&client))
                .await
                .unwrap_or_default();
            let (Some(fields), Some(edits)) = (fields.upgrade(), edits.upgrade()) else {
                return;
            };
            fields.checking.take();
            fields.chips.set_sensitive(true);
            if !button.is_mapped() || !button.is_sensitive() {
                return;
            }
            let locked = locks.get(&tag.name);
            lock.set_visible(locked == Some(true));
            if locked == Some(false) {
                edits.submit(&button, fields.removal(&tag));
            } else {
                fields.confirm_removal(&edits, &tag, locked.is_none());
            }
        });
        self.checking.set(Some(check));
    }

    fn confirm_removal(self: &Rc<Self>, edits: &Rc<Inline>, tag: &Tag, unknown: bool) {
        let edit = self.removal(tag);
        let form = self.tag_form(edits, "Remove address tag?");
        let name = wrapped("", "heading");
        name.set_markup(&tag::name(&tag.name, tag.color.as_deref()));
        form.append(&name);
        let warning = if unknown {
            "Could not check whether this tag locks coins. Removing it may make coins at this address spendable."
        } else {
            "This tag locks coins. Removing it may make coins at this address spendable."
        };
        form.append(&wrapped(warning, "inspector-note"));
        let confirm = gtk::Button::with_label("Remove tag");
        confirm.set_halign(gtk::Align::End);
        confirm.connect_clicked(glib::clone!(
            #[weak]
            edits,
            move |button| edits.submit(button, edit.clone())
        ));
        form.append(&confirm);
        confirm.grab_focus();
    }
}

// Show the whole form, including the choices that arrive after the field gets focus.
fn reveal(form: &gtk::Box) {
    // A tick runs before layout. Wait one frame for the new height.
    let laid_out = Cell::new(false);
    form.add_tick_callback(move |form, _| {
        if !laid_out.replace(true) {
            return glib::ControlFlow::Continue;
        }
        if let Some(viewport) = form
            .ancestor(gtk::Viewport::static_type())
            .and_downcast::<gtk::Viewport>()
        {
            viewport.scroll_to(form, None);
        }
        glib::ControlFlow::Break
    });
}

fn icon(name: &str, tooltip: &str) -> gtk::Button {
    let button = gtk::Button::builder()
        .icon_name(name)
        .tooltip_text(tooltip)
        .css_classes(["flat", "inline-action"])
        .valign(gtk::Align::Center)
        .build();
    button.update_property(&[gtk::accessible::Property::Label(tooltip)]);
    button
}
