//! Keep keyboard focus on the same record as the inspector, including
//! when the details pane temporarily covers the register.

use super::Toolbar;
use crate::screens::edit::Inline;
use adw::prelude::*;
use gtk::glib;
use std::rc::Rc;

pub(super) struct Sheet {
    pub panes: adw::OverlaySplitView,
    pub table: gtk::ColumnView,
    pub selection: gtk::SingleSelection,
    pub search: gtk::SearchEntry,
    pub focus: gtk::Widget,
}

impl Sheet {
    /// Open the row even when the inspector starts folded.
    pub(super) fn inspect(&self, position: u32) {
        self.selection.set_selected(position);
        self.table.add_tick_callback(move |table, _| {
            // The first allocation applies the narrow layout and closes the
            // sidebar. Wait for it before opening the requested record.
            if table
                .model()
                .and_downcast::<gtk::SingleSelection>()
                .is_none_or(|s| s.selected() != position)
            {
                return glib::ControlFlow::Break;
            }
            if table.width() == 0 {
                return glib::ControlFlow::Continue;
            }
            table.scroll_to(position, None, gtk::ListScrollFlags::NONE, None);
            table.emit_by_name::<()>("activate", &[&position]);
            glib::ControlFlow::Break
        });
    }

    pub fn show_details(&self) -> bool {
        self.panes.is_collapsed() || self.panes.shows_sidebar() || self.selection.n_items() == 0
    }

    pub fn connect(&self, toolbar: &Toolbar, previous: Option<&Self>, edits: Option<&Rc<Inline>>) {
        if let Some(edits) = edits.cloned() {
            self.panes.connect_show_sidebar_notify(move |panes| {
                if !panes.shows_sidebar() {
                    edits.cancel();
                }
            });
        }
        self.shortcuts(&toolbar.details, &toolbar.close, edits.cloned());
        self.connect_inspector(&toolbar.details, &toolbar.close);
        self.restore(&toolbar.compact, previous);
    }

    fn connect_inspector(&self, details: &gtk::Button, close: &gtk::Button) {
        let Self {
            table,
            panes,
            selection,
            focus,
            ..
        } = self;
        panes
            .bind_property("show-sidebar", details, "visible")
            .invert_boolean()
            .sync_create()
            .build();
        selection
            .bind_property("selected-item", details, "sensitive")
            .transform_to(|_, item: Option<glib::Object>| Some(item.is_some()))
            .sync_create()
            .build();

        details.connect_clicked(glib::clone!(
            #[weak]
            panes,
            #[weak]
            focus,
            move |_| {
                panes.set_show_sidebar(true);
                focus.grab_focus();
            }
        ));
        let selection = selection.clone();
        table.connect_activate(glib::clone!(
            #[weak]
            details,
            move |_, position| {
                selection.set_selected(position);
                details.emit_clicked();
            }
        ));
        close.connect_clicked(glib::clone!(
            #[weak]
            panes,
            #[weak]
            table,
            move |_| {
                panes.set_show_sidebar(false);
                reveal(&table, true);
            }
        ));
        let search = &self.search;
        search.connect_activate(glib::clone!(
            #[weak]
            table,
            move |_| reveal(&table, true)
        ));
    }

    fn shortcuts(&self, details: &gtk::Button, close: &gtk::Button, edits: Option<Rc<Inline>>) {
        let panes = &self.panes;
        let search = &self.search;
        let keys = gtk::ShortcutController::new();
        keys.set_scope(gtk::ShortcutScope::Global);
        keys.add_shortcut(shortcut(
            "<Control>f",
            glib::clone!(
                #[weak]
                panes,
                #[weak]
                search,
                move || {
                    if panes.is_collapsed() {
                        panes.set_show_sidebar(false);
                    }
                    search.grab_focus();
                }
            ),
        ));
        keys.add_shortcut(shortcut(
            "<Control>i",
            glib::clone!(
                #[weak]
                panes,
                #[weak]
                details,
                #[weak]
                close,
                move || {
                    if panes.shows_sidebar() {
                        close.emit_clicked();
                    } else if details.is_sensitive() {
                        details.emit_clicked();
                    }
                }
            ),
        ));
        panes.add_controller(keys);
        let inspector = panes.sidebar().unwrap();
        let escape = gtk::ShortcutController::new();
        escape.set_propagation_phase(gtk::PropagationPhase::Capture);
        escape.add_shortcut(shortcut(
            "Escape",
            glib::clone!(
                #[weak]
                close,
                move || {
                    if !edits.as_ref().is_some_and(|edits| edits.cancel()) {
                        close.emit_clicked();
                    }
                }
            ),
        ));
        inspector.add_controller(escape);
    }

    // Reopen a narrow inspector only when the edited record is still
    // selected. A filter can hide it and select a different record.
    pub fn reopen(&self, old: &Self) {
        if old.panes.is_collapsed() && old.panes.shows_sidebar() {
            // Keep the first layout from closing the panel and animating it
            // back in. Later window resizes should still fold it as usual.
            self.panes.set_pin_sidebar(true);
            self.panes.add_tick_callback(move |panes, _| {
                if panes.width() == 0 {
                    return glib::ControlFlow::Continue;
                }
                panes.set_pin_sidebar(false);
                glib::ControlFlow::Break
            });
        }
    }

    fn restore(&self, compact: &gtk::ToggleButton, previous: Option<&Self>) {
        let table = &self.table;
        compact.connect_toggled(glib::clone!(
            #[weak]
            table,
            move |button| {
                if button.is_active() {
                    table.add_css_class("compact");
                } else {
                    table.remove_css_class("compact");
                }
                reveal(&table, false);
            }
        ));
        if let Some(old) = previous {
            compact.set_active(old.table.has_css_class("compact"));
            let focus_row = focused(&old.table);
            let focus_search = focused(&old.search);
            let search = self.search.clone();
            let table = table.clone();
            // The new page needs a viewport before GTK can reveal a distant row.
            self.panes.add_tick_callback(move |_, _| {
                reveal(&table, focus_row);
                if focus_search {
                    search.grab_focus();
                }
                glib::ControlFlow::Break
            });
        }
    }
}

fn focused(widget: &impl IsA<gtk::Widget>) -> bool {
    widget
        .root()
        .and_then(|root| root.focus())
        .is_some_and(|focus| focus == *widget.as_ref() || focus.is_ancestor(widget))
}

pub(super) fn shortcut(trigger: &str, run: impl Fn() + 'static) -> gtk::Shortcut {
    gtk::Shortcut::new(
        gtk::ShortcutTrigger::parse_string(trigger),
        Some(gtk::CallbackAction::new(move |_, _| {
            run();
            glib::Propagation::Stop
        })),
    )
}

fn reveal(table: &gtk::ColumnView, focus: bool) {
    let selection = table
        .model()
        .and_downcast::<gtk::SingleSelection>()
        .unwrap();
    let position = selection.selected();
    if position != gtk::INVALID_LIST_POSITION {
        let flags = if focus {
            table.grab_focus();
            gtk::ListScrollFlags::FOCUS
        } else {
            gtk::ListScrollFlags::NONE
        };
        table.scroll_to(position, None, flags, None);
    }
}
