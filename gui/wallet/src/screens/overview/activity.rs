//! Links from the active portfolio to the full ledger on each network.

mod rows;

use super::{Unit, label};
use crate::state::activity::{Activity, Entry, tags};
use adw::prelude::*;
use gtk::Orientation::{Horizontal, Vertical};
use std::{cell::Cell, fs, path::PathBuf, rc::Rc};

/// One desktop preference across portfolios. Keep the choice in memory too,
/// so a read-only state directory does not undo it on the next refresh.
pub struct Attention {
    directory: PathBuf,
    expanded: Cell<bool>,
}

impl Attention {
    const FILE: &str = "needs-attention";

    pub fn load(directory: PathBuf) -> Rc<Self> {
        let saved = fs::read_to_string(directory.join(Self::FILE));
        Rc::new(Self {
            directory,
            expanded: Cell::new(saved.as_deref().ok() != Some("collapsed")),
        })
    }

    fn save(&self, expanded: bool) {
        self.expanded.set(expanded);
        let value = if expanded { "expanded" } else { "collapsed" };
        if fs::create_dir_all(&self.directory).is_err()
            || gtk::glib::file_set_contents(self.directory.join(Self::FILE), value.as_bytes())
                .is_err()
        {
            eprintln!("Could not save the Needs attention preference.");
        }
    }
}

pub(super) fn view(
    activity: &Activity,
    unit: Unit,
    fold: &adw::Breakpoint,
    attention: &Rc<Attention>,
) -> gtk::Grid {
    let section = gtk::Grid::new();
    section.add_css_class("overview-activity");
    let title = label("Recent transactions", "list-title");
    title.set_hexpand(true);
    section.attach(&title, 0, 0, 1, 1);
    let recent = gtk::Box::new(Vertical, 0);
    section.attach(&recent, 0, 1, 1, 1);
    for entry in &activity.recent {
        recent.append(&rows::recent(entry, unit, fold));
    }
    if activity.recent.is_empty() {
        let empty = label("No transactions in this preview", "subtle");
        empty.add_css_class("activity-empty");
        recent.append(&empty);
    }

    let queue = queue(activity, unit);
    if queue.first_child().is_some() {
        let toggle = disclosure(&queue, attention);
        section.attach(&toggle, 1, 0, 1, 1);
        section.attach(&queue, 1, 1, 1, 1);
        let layout = section.layout_manager().unwrap();
        // In a narrow window keep the toggle directly above its items.
        for (child, row) in [
            (toggle.upcast_ref::<gtk::Widget>(), 2i32),
            (queue.upcast_ref(), 3),
        ] {
            let position = layout.layout_child(child);
            fold.add_setter(&position, "column", Some(&0i32.to_value()));
            fold.add_setter(&position, "row", Some(&row.to_value()));
        }
        toggle
            .bind_property("active", &layout.layout_child(&recent), "column-span")
            .transform_to(|_, expanded: bool| Some(if expanded { 1i32 } else { 2 }))
            .sync_create()
            .build();
    }
    section
}

fn queue(activity: &Activity, unit: Unit) -> gtk::Box {
    let queue = gtk::Box::new(Vertical, 0);
    queue.set_hexpand(false);
    queue.add_css_class("attention");
    for entry in &activity.pending {
        queue.append(&rows::pending(entry, unit));
    }
    // Count only the visible preview. A full history read just for this
    // count would make opening the overview expensive.
    let mut groups: Vec<(&Entry, usize)> = Vec::new();
    for entry in &activity.recent {
        if tags(&entry.tx).next().is_none() {
            if let Some((_, count)) = groups.iter_mut().find(|(e, _)| e.network == entry.network) {
                *count += 1;
            } else {
                groups.push((entry, 1));
            }
        }
    }
    for (entry, count) in groups {
        queue.append(&rows::untagged(entry, count));
    }
    queue
}

fn disclosure(queue: &gtk::Box, attention: &Rc<Attention>) -> gtk::ToggleButton {
    let row = gtk::Box::new(Horizontal, 10);
    let title = label("Needs attention", "heading");
    title.set_hexpand(true);
    row.append(&title);
    let arrow = gtk::Image::new();
    row.append(&arrow);
    let toggle = gtk::ToggleButton::builder()
        .css_classes(["flat", "attention-toggle"])
        .child(&row)
        .hexpand(false)
        .active(attention.expanded.get())
        .build();
    toggle
        .bind_property("active", queue, "visible")
        .sync_create()
        .build();
    let update = move |toggle: &gtk::ToggleButton| {
        let (icon, hint) = if toggle.is_active() {
            ("pan-down-symbolic", "Collapse Needs attention")
        } else {
            ("pan-end-symbolic", "Expand Needs attention")
        };
        arrow.set_icon_name(Some(icon));
        toggle.set_tooltip_text(Some(hint));
        toggle.update_state(&[gtk::accessible::State::Expanded(Some(toggle.is_active()))]);
    };
    update(&toggle);
    let attention = attention.clone();
    toggle.connect_toggled(move |toggle| {
        update(toggle);
        attention.save(toggle.is_active());
    });
    toggle
}

#[cfg(test)]
mod tests;
