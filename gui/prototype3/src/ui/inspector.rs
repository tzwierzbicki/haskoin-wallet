//! The inspector, the pane at the right of the page: the details of the
//! selected row, and the actions on it in a bar at its bottom.

use adw::prelude::*;

use super::widgets::label;

/// The pane at the right: a header with a title and a button that closes
/// it, a body that scrolls, and a bar of actions at the bottom
pub struct Inspector {
    pub widget: adw::ToolbarView,
    /// The button of its header bar that closes it
    pub close: gtk::Button,
    title: gtk::Label,
    body: gtk::ScrolledWindow,
    actions: gtk::Box,
}

impl Inspector {
    /// An empty inspector
    pub fn new() -> Inspector {
        let title = label("", &["heading"]);
        title.add_css_class("pane-title");
        title.set_ellipsize(gtk::pango::EllipsizeMode::End);
        let close = gtk::Button::builder()
            .icon_name("sidebar-show-right-symbolic")
            .tooltip_text("Hide the Details (Ctrl+I)")
            .build();
        let header = gtk::Box::new(gtk::Orientation::Horizontal, 8);
        header.add_css_class("record-heading");
        title.set_hexpand(true);
        close.add_css_class("flat");
        header.append(&title);
        header.append(&close);
        let body = gtk::ScrolledWindow::builder()
            // Never would propagate the widest field's minimum width to
            // the split view, overriding even a fixed sidebar width.
            .hscrollbar_policy(gtk::PolicyType::Automatic)
            .vexpand(true)
            .build();
        let actions = gtk::Box::new(gtk::Orientation::Horizontal, 8);
        actions.add_css_class("inspector-actions");
        let widget = adw::ToolbarView::new();
        widget.add_top_bar(&header);
        widget.set_content(Some(&body));
        widget.add_bottom_bar(&actions);
        widget.add_css_class("inspector");
        Inspector {
            widget,
            close,
            title,
            body,
            actions,
        }
    }

    /// Show a body under a title; the bar of actions hides when there is
    /// none
    pub fn show(&self, title: &str, body: &impl IsA<gtk::Widget>, actions: &[gtk::Button]) {
        self.title.set_text(title);
        self.body.set_child(Some(body));
        while let Some(child) = self.actions.first_child() {
            self.actions.remove(&child);
        }
        for action in actions {
            action.set_hexpand(true);
            self.actions.append(action);
        }
        self.actions.set_visible(!actions.is_empty());
    }
}
