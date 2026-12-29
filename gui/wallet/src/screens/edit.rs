//! Capture the selected record for each edit. Only an explicit user action
//! submits a write, whether in the inspector or in a separate dialog.

mod directory;
mod inline;
mod picker;
mod records;
mod suggestions;
#[cfg(test)]
mod tests;

use super::{failure, label, wrapped};
use crate::state::Problem;
use adw::prelude::*;
use gtk::{
    Orientation::{Horizontal, Vertical},
    gio, glib,
};
use hw_client::{Client, Edit, PortfolioScope};
pub use inline::Inline;
use std::cell::Cell;

const COLOURS: [&str; 7] = ["None", "Red", "Green", "Yellow", "Blue", "Magenta", "Cyan"];
const TAG_RULES: &str =
    "Start with a letter a–z or a digit. Use up to 32 letters, digits, dashes or underscores.";

pub struct Form {
    title: &'static str,
    subtitle: String,
    scope: Option<PortfolioScope>,
    fields: gtk::Box,
    submit: gtk::Button,
    read: Box<dyn FnOnce() -> Edit>,
    picker: Option<picker::Picker>,
}

impl Form {
    fn new(title: &'static str, action: &str, read: impl FnOnce() -> Edit + 'static) -> Self {
        let fields = gtk::Box::new(Vertical, 12);
        fields.add_css_class("edit-fields");
        let submit = gtk::Button::with_label(action);
        submit.add_css_class("suggested-action");
        Self {
            title,
            subtitle: "All wallets and portfolios".into(),
            scope: None,
            fields,
            submit,
            read: Box::new(read),
            picker: None,
        }
    }

    fn destructive(&self) {
        self.submit.remove_css_class("suggested-action");
        self.submit.add_css_class("destructive-action");
    }

    fn note(&self, text: &str) {
        self.fields.append(&wrapped(text, "subtle"));
    }

    fn identifier(&self, text: &str) {
        self.fields.append(&wrapped(text, "edit-id"));
    }

    fn field(&self, title: &str, widget: &impl IsA<gtk::Widget>) {
        let group = gtk::Box::new(Vertical, 5);
        group.append(&label(title, "heading"));
        widget
            .as_ref()
            .update_property(&[gtk::accessible::Property::Label(title)]);
        group.append(widget);
        self.fields.append(&group);
    }

    fn require(&self, entry: &gtk::Entry) {
        self.submit.set_sensitive(!entry.text().is_empty());
        let button = self.submit.downgrade();
        entry.connect_changed(move |entry| {
            if let Some(button) = button.upgrade() {
                button.set_sensitive(!entry.text().is_empty());
            }
        });
    }

    pub fn present(
        mut self,
        window: &adw::ApplicationWindow,
        client: Client,
        refresh: impl FnOnce() + 'static,
    ) {
        let bar = adw::HeaderBar::new();
        bar.set_title_widget(Some(&adw::WindowTitle::new(self.title, &self.subtitle)));
        let toolbar = adw::ToolbarView::new();
        toolbar.add_top_bar(&bar);
        let scroll = gtk::ScrolledWindow::builder()
            .hscrollbar_policy(gtk::PolicyType::Never)
            .propagate_natural_height(true)
            .max_content_height(335)
            .min_content_height(130)
            .child(&self.fields)
            .build();
        toolbar.set_content(Some(&scroll));
        let actions = gtk::Box::new(Horizontal, 12);
        actions.add_css_class("edit-actions");
        actions.set_halign(gtk::Align::End);
        let cancel = gtk::Button::with_label("Cancel");
        actions.append(&cancel);
        actions.append(&self.submit);
        toolbar.add_bottom_bar(&actions);
        let dialog = adw::Dialog::builder()
            .title(self.title)
            .content_width(510)
            .child(&toolbar)
            .build();
        cancel.connect_clicked(glib::clone!(
            #[weak]
            dialog,
            move |_| {
                dialog.close();
            }
        ));
        if let Some(picker) = self.picker.take() {
            picker.load(client.clone());
        }
        self.connect(&dialog, &scroll, &cancel, client, refresh);
        dialog.present(Some(window));
    }

    fn connect(
        self,
        dialog: &adw::Dialog,
        scroll: &gtk::ScrolledWindow,
        cancel: &gtk::Button,
        client: Client,
        refresh: impl FnOnce() + 'static,
    ) {
        let pending = Cell::new(Some((self.read, client, refresh)));
        let scope = self.scope;
        self.submit.connect_clicked(glib::clone!(
            #[weak]
            dialog,
            #[weak]
            scroll,
            #[weak]
            cancel,
            move |submit| {
                if !submit.is_sensitive() || !dialog.is_mapped() {
                    return;
                }
                let Some((read, client, refresh)) = pending.take() else {
                    return;
                };
                let edit = read();
                dialog.set_can_close(false);
                cancel.set_sensitive(false);
                submit.set_sensitive(false);
                submit.set_label("Saving…");
                scroll.set_sensitive(false);
                let submit = submit.clone();
                glib::spawn_future_local(async move {
                    let result = write(client, scope, edit).await;
                    dialog.set_can_close(true);
                    cancel.set_sensitive(true);
                    cancel.set_label("Close");
                    submit.set_visible(false);
                    scroll.set_sensitive(true);
                    cancel.grab_focus();
                    match result.notice {
                        None => {
                            dialog.close();
                        }
                        Some((title, message)) => outcome(&scroll, title, &message),
                    }
                    refresh();
                });
            }
        ));
    }
}

/// A confirmed edit may still carry a notice. A lost reply is never
/// evidence that a write failed, so callers always refresh.
pub struct Outcome {
    pub saved: Option<Edit>,
    pub notice: Option<(&'static str, String)>,
}

pub async fn write(client: Client, scope: Option<PortfolioScope>, edit: Edit) -> Outcome {
    let result =
        gio::spawn_blocking(move || client.edit(scope, &edit).map(|notice| (edit, notice))).await;
    let warning = match result {
        Ok(Ok((edit, notice))) => {
            return Outcome {
                saved: Some(edit),
                notice: (!notice.is_empty()).then_some(("Changes saved", notice)),
            };
        }
        Ok(Err(error)) if error.edit_refused() => {
            let problem = Problem::from(error);
            (failure::title(&problem, "Change refused"), problem.detail())
        }
        _ => (
            "Could not confirm the change",
            "The change may have been saved. Check the refreshed records before trying again."
                .into(),
        ),
    };
    Outcome {
        saved: None,
        notice: Some(warning),
    }
}

fn outcome(scroll: &gtk::ScrolledWindow, title: &str, message: &str) {
    let body = gtk::Box::new(Vertical, 12);
    body.add_css_class("edit-fields");
    body.append(&wrapped(title, "title-3"));
    let detail = wrapped(message, "body");
    detail.set_selectable(true);
    body.append(&detail);
    scroll.set_child(Some(&body));
    scroll.vadjustment().set_value(0.);
}

// Only used with a fixed, nonempty string list.
fn selected(choice: &gtk::DropDown) -> String {
    choice
        .selected_item()
        .and_downcast::<gtk::StringObject>()
        .expect("a selected string")
        .string()
        .into()
}
