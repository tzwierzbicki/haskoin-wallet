//! One editor per register. Replacing the selection also replaces the draft.
//! The window supplies the scoped write callback, never an exported save action.

use super::{suggestions::Suggestions, wrapped};
use crate::{screens::ledger::tag, state::TagLocks};
use adw::prelude::*;
use gtk::{
    Orientation::{Horizontal, Vertical},
    gio, glib,
};
use hw_client::{Client, Edit, Record, Tag};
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
    current: RefCell<Option<Rc<Fields>>>,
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
        let Some(fields) = self.current.borrow().clone() else {
            return false;
        };
        if let Some(button) = fields.cancel() {
            button.grab_focus();
            return true;
        }
        false
    }

    pub fn clear(&self) {
        self.current.take();
    }

    pub fn fields(
        self: &Rc<Self>,
        record: Record,
        title: &gtk::Label,
        label: Option<&str>,
        tags: &[Tag],
    ) -> (gtk::Box, gtk::Box) {
        let fields = Rc::new(Fields::new(record));
        fields.heading.append(title);
        title.set_hexpand(true);
        if let Some(label) = label {
            fields.add_pencil(self, label);
        }
        fields.add_tags(self, tags);
        fields.set_enabled(self.enabled.get());
        let widgets = (fields.title.clone(), fields.tags.clone());
        self.current.replace(Some(fields));
        widgets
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

struct Fields {
    record: Record,
    title: gtk::Box,
    heading: gtk::Box,
    tags: gtk::Box,
    chips: adw::WrapBox,
    pencil: gtk::Button,
    add: gtk::Button,
    checking: Cell<Option<glib::JoinHandle<()>>>,
}

impl Fields {
    fn new(record: Record) -> Self {
        let title = gtk::Box::new(Vertical, 0);
        let heading = gtk::Box::new(Horizontal, 6);
        title.append(&heading);
        let tags = gtk::Box::new(Vertical, 7);
        let chips = adw::WrapBox::builder()
            .child_spacing(6)
            .line_spacing(5)
            .build();
        tags.append(&chips);
        let pencil = icon("document-edit-symbolic", "Edit label");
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
            title,
            heading,
            tags,
            chips,
            pencil,
            add,
            checking: Cell::default(),
        }
    }

    fn set_enabled(&self, enabled: bool) {
        if !enabled {
            self.cancel();
        }
        self.pencil.set_sensitive(enabled);
        self.chips.set_sensitive(enabled);
    }

    fn cancel(&self) -> Option<&gtk::Button> {
        if let Some(check) = self.checking.take() {
            check.abort();
            self.chips.set_sensitive(true);
            return Some(&self.add);
        }
        let label = self.heading.next_sibling();
        let tags = self.chips.next_sibling();
        if let Some(editor) = label {
            self.title.remove(&editor);
            self.heading.set_visible(true);
            Some(&self.pencil)
        } else if let Some(editor) = tags {
            self.tags.remove(&editor);
            self.add.set_visible(true);
            Some(&self.add)
        } else {
            None
        }
    }

    fn add_pencil(self: &Rc<Self>, edits: &Rc<Inline>, text: &str) {
        self.heading.append(&self.pencil);
        let text = text.to_owned();
        self.pencil.connect_clicked(glib::clone!(
            #[weak(rename_to = fields)]
            self,
            #[weak]
            edits,
            move |_| {
                fields.cancel();
                let input = gtk::Entry::builder()
                    .text(&text)
                    .hexpand(true)
                    .width_chars(6)
                    .placeholder_text("Label")
                    .build();
                input.update_property(&[gtk::accessible::Property::Label("Label")]);
                let save = icon("object-select-symbolic", "Save label");
                save.add_css_class("suggested-action");
                save.remove_css_class("flat");
                save.set_sensitive(false);
                let original = text.clone();
                input.connect_changed(glib::clone!(
                    #[weak]
                    save,
                    move |entry| save.set_sensitive(entry.text().as_str() != original)
                ));
                input.connect_activate(glib::clone!(
                    #[weak]
                    save,
                    move |_| save.emit_clicked()
                ));
                save.connect_clicked(glib::clone!(
                    #[weak]
                    fields,
                    #[weak]
                    edits,
                    #[weak]
                    input,
                    move |button| edits.submit(
                        button,
                        Edit::Label {
                            record: fields.record.clone(),
                            label: input.text().into()
                        }
                    )
                ));
                let row = gtk::Box::new(Horizontal, 4);
                row.append(&input);
                row.append(&save);
                row.append(&fields.cancel_button());
                let form = gtk::Box::new(Vertical, 5);
                form.append(&row);
                form.append(&wrapped(
                    if fields.is_address() {
                        "Leave blank to clear the label."
                    } else {
                        "Applies across portfolios and networks. Leave blank to clear."
                    },
                    "inspector-note",
                ));
                fields.heading.set_visible(false);
                fields.title.append(&form);
                input.grab_focus();
            }
        ));
    }

    fn is_address(&self) -> bool {
        matches!(self.record, Record::Address { .. })
    }

    fn cancel_button(self: &Rc<Self>) -> gtk::Button {
        let cancel = icon("window-close-symbolic", "Cancel");
        cancel.connect_clicked(glib::clone!(
            #[weak(rename_to = fields)]
            self,
            move |_| {
                if let Some(button) = fields.cancel() {
                    button.grab_focus();
                }
            }
        ));
        cancel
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
            move |_| {
                let Some(handler) = edits.handler.get() else {
                    return;
                };
                fields.cancel();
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
                let caption = if fields.is_address() {
                    "Address tag"
                } else {
                    "Transaction tag · All portfolios"
                };
                let form = fields.tag_form(caption);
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

    fn tag_form(self: &Rc<Self>, caption: &str) -> gtk::Box {
        let form = gtk::Box::new(Vertical, 5);
        let row = gtk::Box::new(Horizontal, 5);
        let heading = wrapped(caption, "inspector-key");
        heading.set_hexpand(true);
        row.append(&heading);
        row.append(&self.cancel_button());
        form.append(&row);
        self.add.set_visible(false);
        self.tags.append(&form);
        reveal(&form);
        form
    }

    fn chip(self: &Rc<Self>, edits: &Rc<Inline>, tag: &Tag) -> gtk::Box {
        let chip = tag::chip(tag);
        chip.add_css_class("editable-tag");
        let lock = self.is_address().then(|| {
            let lock = gtk::Image::builder()
                .icon_name("changes-prevent-symbolic")
                .pixel_size(13)
                .tooltip_text("Locks coins")
                .visible(edits.locks.get(&tag.name) == Some(true))
                .build();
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
                fields.cancel();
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
        let form = self.tag_form("Remove address tag?");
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

// The address QR code can put the tag editor below the fold. Show the
// whole form, including the choices that arrive after the field gets focus.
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
