//! Tag settings are database-wide. Keep the switch and colour selection on
//! the saved values until the refresh shows what hw actually changed.

use super::{Inline, reveal, tag, wrapped};
use crate::screens::{edit::COLOURS, label};
use adw::prelude::*;
use gtk::{
    Orientation::{Horizontal, Vertical},
    glib,
};
use hw_client::{Edit, TagUsage};
use std::rc::Rc;

pub(super) struct Settings {
    pub body: gtk::Box,
    lock: gtk::Switch,
    prompt: gtk::Box,
}

impl Settings {
    pub fn new(edits: &Rc<Inline>, tag: &TagUsage) -> Self {
        let body = gtk::Box::new(Vertical, 8);
        let colours = palette(edits, tag);
        body.append(&row("Colour", &colours));

        let lock = gtk::Switch::builder()
            .active(tag.locks_coins)
            .valign(gtk::Align::Center)
            .build();
        lock.update_property(&[gtk::accessible::Property::Label("Locks coins")]);
        body.append(&row("Locks coins", &lock));
        let prompt = confirmation(edits, tag);
        prompt.set_visible(false);
        body.append(&prompt);
        prompt
            .bind_property("visible", &colours, "sensitive")
            .invert_boolean()
            .sync_create()
            .build();

        let saved = tag.locks_coins;
        lock.connect_state_set(glib::clone!(
            #[weak]
            prompt,
            #[upgrade_or]
            glib::Propagation::Stop,
            move |switch, requested| {
                // Restoring the saved position also emits state-set.
                if requested == saved {
                    return glib::Propagation::Stop;
                }
                switch.set_active(saved);
                if switch.is_sensitive() && switch.is_mapped() {
                    let show = !prompt.is_visible();
                    prompt.set_visible(show);
                    if show {
                        reveal(&prompt);
                    }
                }
                glib::Propagation::Stop
            }
        ));
        Self { body, lock, prompt }
    }

    pub fn cancel(&self) -> Option<gtk::Widget> {
        if !self.prompt.property::<bool>("visible") {
            return None;
        }
        self.prompt.set_visible(false);
        Some(self.lock.clone().upcast())
    }
}

fn row(caption: &str, control: &impl IsA<gtk::Widget>) -> gtk::Box {
    let row = gtk::Box::new(Horizontal, 8);
    let key = label(caption, "ledger-muted");
    key.set_hexpand(true);
    row.append(&key);
    row.append(control);
    row
}

fn palette(edits: &Rc<Inline>, tag: &TagUsage) -> gtk::Box {
    let choices = gtk::Box::new(Horizontal, 3);
    choices.update_property(&[gtk::accessible::Property::Label("Colour")]);
    for name in COLOURS {
        let color = (name != "None").then(|| name.to_ascii_lowercase());
        let selected = tag.color == color;
        let swatch = gtk::ToggleButton::builder()
            .active(selected)
            .tooltip_text(name)
            .child(&tag::swatch(color.as_deref()))
            .css_classes(["flat", "tag-colour"])
            .build();
        swatch.update_property(&[gtk::accessible::Property::Label(name)]);
        let edit = Edit::TagColor {
            tag: tag.name.clone(),
            color,
        };
        swatch.connect_clicked(glib::clone!(
            #[weak]
            edits,
            move |button| {
                button.set_active(selected);
                if !selected {
                    edits.submit(button.upcast_ref(), edit.clone());
                }
            }
        ));
        choices.append(&swatch);
    }
    choices
}

fn confirmation(edits: &Rc<Inline>, tag: &TagUsage) -> gtk::Box {
    let (action, warning) = if tag.locks_coins {
        (
            "Unlock coins",
            "Coins at every address with this tag may become spendable. Other locks still apply.",
        )
    } else {
        (
            "Lock coins",
            "Lock current and future coins at every address with this tag. This can prevent signing or sending pending payments. Payments already sent are unaffected.",
        )
    };
    let prompt = gtk::Box::new(Vertical, 6);
    prompt.append(&wrapped(warning, "inspector-note"));
    let actions = gtk::Box::new(Horizontal, 6);
    actions.set_halign(gtk::Align::End);
    let confirm = gtk::Button::with_label(action);
    let edit = Edit::TagLock {
        tag: tag.name.clone(),
        locked: !tag.locks_coins,
    };
    confirm.connect_clicked(glib::clone!(
        #[weak]
        edits,
        move |button| edits.submit(button, edit.clone())
    ));
    actions.append(&confirm);
    actions.append(&edits.cancel_button());
    prompt.append(&actions);
    prompt
}
