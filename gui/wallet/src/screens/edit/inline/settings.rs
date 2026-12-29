//! Keep the manual lock switch, tag lock switch and colour selection on
//! the saved values until the refresh shows what hw actually changed.

use super::{Inline, reveal, tag, wrapped};
use crate::screens::{edit::COLOURS, label};
use adw::prelude::*;
use gtk::{
    Orientation::{Horizontal, Vertical},
    glib,
};
use hw_client::{Coin, CoinLock, Edit, TagUsage};
use std::rc::Rc;

pub(super) struct Settings {
    pub body: gtk::Box,
    lock: gtk::Switch,
    prompt: gtk::Box,
}

impl Settings {
    pub fn tag(edits: &Rc<Inline>, tag: &TagUsage) -> Self {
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
        let edit = Edit::TagLock {
            tag: tag.name.clone(),
            locked: !tag.locks_coins,
        };
        let settings = Self::new(edits, "Locks coins", tag.locks_coins, action, warning, edit);
        let colours = palette(edits, tag);
        settings.body.prepend(&row("Colour", &colours));
        settings
            .prompt
            .bind_property("visible", &colours, "sensitive")
            .invert_boolean()
            .sync_create()
            .build();
        settings
    }

    pub fn coin(edits: &Rc<Inline>, coin: &Coin) -> Option<Self> {
        // The manual lock is independent of any lock on the address.
        let (saved, action, warning) = match coin.lock {
            Some(CoinLock::User) => (
                true,
                "Unlock coin",
                "Remove your lock on this coin. Other restrictions can still prevent spending.",
            ),
            None | Some(CoinLock::Tag) => (
                false,
                "Lock coin",
                "Keep this coin out of payments until you unlock it.",
            ),
            Some(CoinLock::Transaction | CoinLock::Replacement | CoinLock::Tokens) => return None,
        };
        let edit = Edit::CoinLock {
            network: edits.network.clone(),
            outpoint: coin.outpoint.clone(),
            locked: !saved,
        };
        Some(Self::new(
            edits,
            "Manual lock",
            saved,
            action,
            warning,
            edit,
        ))
    }

    fn new(
        edits: &Rc<Inline>,
        caption: &str,
        saved: bool,
        action: &str,
        warning: &str,
        edit: Edit,
    ) -> Self {
        let body = gtk::Box::new(Vertical, 8);
        let lock = gtk::Switch::builder()
            .active(saved)
            .valign(gtk::Align::Center)
            .build();
        lock.update_property(&[gtk::accessible::Property::Label(caption)]);
        body.append(&row(caption, &lock));
        let prompt = confirmation(edits, action, warning, edit);
        prompt.set_visible(false);
        body.append(&prompt);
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

fn confirmation(edits: &Rc<Inline>, action: &str, warning: &str, edit: Edit) -> gtk::Box {
    let prompt = gtk::Box::new(Vertical, 6);
    prompt.append(&wrapped(warning, "inspector-note"));
    let actions = gtk::Box::new(Horizontal, 6);
    actions.set_halign(gtk::Align::End);
    let confirm = gtk::Button::with_label(action);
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
