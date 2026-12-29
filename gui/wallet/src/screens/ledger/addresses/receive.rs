//! Address creation is local to the receiving chain. The list filters
//! stay in place while the user chooses a type for the new address.

use super::super::navigation::shortcut;
use super::{Register, TYPES, table};
use adw::prelude::*;
use gtk::{Orientation::Horizontal, gio, glib};
use hw_client::{Address, Client};
use std::rc::Rc;

pub(super) struct Controls {
    new: gtk::Button,
    slot: gtk::Stack,
}

impl Controls {
    pub(super) fn new(bar: &adw::WrapBox, filters: gtk::Box, chain: &adw::ToggleGroup) -> Self {
        let new = gtk::Button::builder()
            .child(
                &adw::ButtonContent::builder()
                    .icon_name("list-add-symbolic")
                    .label("New address")
                    .build(),
            )
            .css_classes(["new-address"])
            .sensitive(false)
            .build();
        new.update_property(&[gtk::accessible::Property::Label("New address")]);
        filters.append(&new);
        let slot = gtk::Stack::builder()
            .hhomogeneous(false)
            .vhomogeneous(false)
            .build();
        slot.add_named(&filters, Some("filters"));
        bar.append(&slot);
        new.set_visible(chain.active() == 0);
        chain.connect_active_notify(glib::clone!(
            #[weak]
            slot,
            #[weak]
            new,
            move |chain| {
                dismiss(&slot);
                new.set_visible(chain.active() == 0);
            }
        ));
        Self { new, slot }
    }
}

impl Register {
    pub fn set_creation_enabled(&self, enabled: bool) {
        self.create.new.set_sensitive(enabled);
        if !enabled {
            dismiss(&self.create.slot);
        }
    }

    pub fn connect_create(
        &self,
        client: Client,
        accounts: &[String],
        issue: impl Fn(&str) + 'static,
    ) {
        let accounts = accounts.to_vec();
        let kind = self.kind.clone();
        let slot = self.create.slot.downgrade();
        let issue = Rc::new(issue);
        self.create.new.connect_clicked(move |button| {
            let Some(slot) = slot.upgrade() else { return };
            if !button.is_mapped() || !button.is_sensitive() {
                return;
            }
            match accounts.as_slice() {
                [only] => issue(only),
                [_, _] if kind.selected() == 0 => choose(&slot, &client, issue.clone()),
                [_, _] => {
                    if let Some(kind) = TYPES.get(kind.selected() as usize) {
                        issue(kind);
                    }
                }
                _ => (),
            }
        });
    }

    // Remove the old QR code while writing. An uncertain outcome must
    // never present a previously selected address as the new one.
    pub fn clear_address(&self) {
        self.sheet.selection.set_autoselect(false);
        self.sheet.selection.set_can_unselect(true);
        self.sheet
            .selection
            .set_selected(gtk::INVALID_LIST_POSITION);
    }

    pub fn reset_creation_filters(&self) {
        self.sheet.search.set_text("");
        self.usage.set_selected(0);
    }

    /// Reveal the exact result, even if another process issued a newer
    /// address while the list was refreshing.
    pub fn show_created(&self, issued: &Address) -> bool {
        let selection = &self.sheet.selection;
        let position = || {
            (0..selection.n_items()).find(|&i| {
                let row = &self.rows[table::row_index(selection, i)];
                !row.internal
                    && row.address == issued.address
                    && row.account_type == issued.account_type
                    && row.index == issued.index
            })
        };
        let Some(index) = position().or_else(|| {
            self.reset_creation_filters();
            position()
        }) else {
            return false;
        };
        self.sheet.inspect(index);
        true
    }
}

fn dismiss(slot: &gtk::Stack) {
    if let Some(form) = slot.child_by_name("choice") {
        slot.set_visible_child_name("filters");
        slot.remove(&form);
    }
}

fn choose(slot: &gtk::Stack, client: &Client, issue: Rc<impl Fn(&str) + 'static>) {
    let form = gtk::Box::new(Horizontal, 6);
    let types = adw::ToggleGroup::new();
    types
        .upcast_ref::<gtk::Widget>()
        .update_property(&[gtk::accessible::Property::Label("New address type")]);
    for name in &TYPES[1..] {
        types.add(adw::Toggle::builder().name(*name).label(*name).build());
    }
    types.set_active(gtk::INVALID_LIST_POSITION);
    types.set_sensitive(false);
    let create = gtk::Button::with_label("Create");
    create.add_css_class("suggested-action");
    create.set_sensitive(false);
    let cancel = gtk::Button::with_label("Cancel");
    cancel.add_css_class("flat");
    form.append(&types);
    form.append(&create);
    form.append(&cancel);
    slot.add_named(&form, Some("choice"));
    slot.set_visible_child(&form);
    cancel.connect_clicked(glib::clone!(
        #[weak]
        slot,
        move |_| dismiss(&slot)
    ));
    let escape = gtk::ShortcutController::new();
    escape.set_scope(gtk::ShortcutScope::Global);
    escape.add_shortcut(shortcut(
        "Escape",
        glib::clone!(
            #[weak]
            slot,
            move || dismiss(&slot)
        ),
    ));
    form.add_controller(escape);
    types.connect_active_notify(glib::clone!(
        #[weak]
        create,
        move |group| {
            create.set_sensitive(group.active_name().is_some());
        }
    ));
    create.connect_clicked(glib::clone!(
        #[weak]
        types,
        move |button| {
            if button.is_mapped()
                && button.is_sensitive()
                && let Some(name) = types.active_name()
            {
                issue(&name);
            }
        }
    ));

    read_default(client.clone(), &types);
}

// A late read cannot change a different form after Cancel. If settings
// are unavailable, leave both toggles off until the user picks one.
fn read_default(client: Client, types: &adw::ToggleGroup) {
    let types = types.downgrade();
    glib::spawn_future_local(async move {
        let result = gio::spawn_blocking(move || client.receiving_defaults()).await;
        if let Some(types) = types.upgrade() {
            if let Ok(Ok((_, name))) = result {
                types.set_active_name(Some(&name));
            }
            types.set_sensitive(true);
        }
    });
}
