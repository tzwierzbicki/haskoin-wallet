//! Keep rendering and file IO off the GTK thread. A missing viewer must
//! still let the user save a successfully generated report.

use super::{Request, file::Artifact, label, sheet, wrapped};
use crate::{screens::failure, state::Problem};
use adw::prelude::*;
use gtk::{
    Orientation::{Horizontal, Vertical},
    gio, glib,
};
use hw_client::{Client, Report};
use std::{cell::Cell, rc::Rc, sync::Arc};

const PDF_UNAVAILABLE: &str =
    "PDF preview unavailable. Check that pdfinfo and pdftoppm are installed.";

pub(super) fn open(parent: &gtk::Button, request: Request) {
    let toolbar = adw::ToolbarView::new();
    let bar = adw::HeaderBar::new();
    let save = gtk::Button::builder()
        .label("Save As…")
        .sensitive(false)
        .css_classes(["suggested-action"])
        .build();
    bar.pack_end(&save);
    toolbar.add_top_bar(&bar);
    let mut summary = request.summary;
    match &request.report {
        Report::Sheet => summary.push_str("  ·  Includes the address book and all portfolio rows"),
        Report::Balances { holder, .. } | Report::Statement { holder, .. }
            if !holder.is_empty() =>
        {
            let holder = glib::markup_escape_text(holder);
            summary.push_str(&format!("  ·  Holder “{holder}”"));
        }
        _ => (),
    }
    let scope = wrapped("", "report-summary");
    scope.set_markup(&summary);
    scope.set_lines(3);
    scope.set_ellipsize(gtk::pango::EllipsizeMode::End);
    scope.set_tooltip_markup(Some(&summary));
    toolbar.add_top_bar(&scope);
    let message = wrapped("", "report-summary");
    message.set_visible(false);
    toolbar.add_bottom_bar(&message);
    let content = adw::Bin::new();
    let spinner = gtk::Spinner::builder().spinning(true).build();
    content.set_child(Some(&spinner));
    toolbar.set_content(Some(&content));
    let dialog = adw::Dialog::builder()
        .title(request.title)
        .content_width(900)
        .content_height(760)
        .child(&toolbar)
        .build();
    dialog.present(Some(parent));

    let dialog = dialog.downgrade();
    glib::spawn_future_local(async move {
        let result = gio::spawn_blocking(move || {
            let file = Artifact::generate(&Client::new("hw"), &request.report, &request.filter)?;
            let preview = Preview::read(&file, &request.report);
            Ok::<_, Problem>((Arc::new(file), preview))
        })
        .await
        .unwrap_or_else(|_| Err("The report writer stopped.".into()));
        let Some(dialog) = dialog.upgrade() else {
            return;
        };
        match result {
            Err(error) => {
                content.set_child(Some(&failure::page(
                    &error,
                    "Could not generate the report",
                )));
                // Refresh the list behind the dialog. Never retry the export.
                if error.reason() == Some(hw_client::Reason::UnknownPortfolio)
                    && let Some(window) = dialog.root().and_downcast::<adw::ApplicationWindow>()
                {
                    let _ = WidgetExt::activate_action(&window, "win.refresh", None);
                }
            }
            Ok((file, preview)) => {
                content.set_child(Some(&preview.view(&file)));
                connect_save(&save, &dialog, message, file);
            }
        }
    });
}

fn connect_save(
    save: &gtk::Button,
    dialog: &adw::Dialog,
    message: gtk::Label,
    file: Arc<Artifact>,
) {
    save.set_sensitive(true);
    save.connect_clicked(glib::clone!(
        #[weak]
        dialog,
        move |button| {
            button.set_sensitive(false);
            message.set_visible(false);
            dialog.set_can_close(false);
            let (file, button, message) = (file.clone(), button.clone(), message.clone());
            glib::spawn_future_local(async move {
                let result = choose(&dialog, file).await;
                dialog.set_can_close(true);
                button.set_sensitive(true);
                match result {
                    Ok(None) => (),
                    Ok(Some(path)) => {
                        message.set_text(&format!("Saved to {path}"));
                        message.remove_css_class("error");
                        message.set_visible(true);
                    }
                    Err(reason) => {
                        message.set_text(reason);
                        message.add_css_class("error");
                        message.set_visible(true);
                    }
                }
            });
        }
    ));
}

async fn choose(dialog: &adw::Dialog, file: Arc<Artifact>) -> Result<Option<String>, &'static str> {
    let window = dialog.root().and_downcast::<gtk::Window>();
    let chooser = gtk::FileDialog::builder()
        .title("Save report")
        .accept_label("Save")
        .initial_name(file.path().file_name().unwrap().to_string_lossy())
        .build();
    let target = match chooser.save_future(window.as_ref()).await {
        Ok(target) => target,
        Err(e)
            if e.matches(gtk::DialogError::Dismissed) || e.matches(gtk::DialogError::Cancelled) =>
        {
            return Ok(None);
        }
        Err(_) => return Err("Could not open the file chooser."),
    };
    let path = target.path().ok_or("Choose a local folder.")?;
    let name = path.display().to_string();
    gio::spawn_blocking(move || file.save(&path))
        .await
        .map_err(|_| "Saving stopped.")??;
    Ok(Some(name))
}

fn notice(text: &str) -> gtk::Widget {
    let text = wrapped(text, "report-preview");
    text.set_halign(gtk::Align::Center);
    text.upcast()
}

enum Preview {
    Pdf(u32),
    Text(String, bool),
    Tabs(Vec<sheet::Sheet>),
    Unavailable(String),
}

impl Preview {
    fn read(file: &Artifact, report: &Report) -> Self {
        match report {
            Report::Sheet => sheet::preview(file.path())
                .map(Self::Tabs)
                .unwrap_or_else(Self::Unavailable),
            Report::Journal => file
                .journal()
                .map(|(text, more)| Self::Text(text, more))
                .unwrap_or_else(|| Self::Unavailable("Could not read the journal.".into())),
            _ => file
                .pages()
                .map(Self::Pdf)
                .unwrap_or_else(|| Self::Unavailable(PDF_UNAVAILABLE.into())),
        }
    }

    fn view(self, file: &Arc<Artifact>) -> gtk::Widget {
        match self {
            Self::Pdf(pages) => pdf(file, pages),
            Self::Text(text, more) => journal(&text, more),
            Self::Tabs(tabs) => spreadsheet(tabs),
            Self::Unavailable(reason) => {
                notice(&format!("{reason}\nYou can still save the complete file."))
            }
        }
    }
}

fn journal(text: &str, more: bool) -> gtk::Widget {
    let body = gtk::Box::new(Vertical, 8);
    if more {
        body.append(&notice(
            "Showing the first 128 KiB. Save As includes the full journal.",
        ));
    }
    let view = gtk::TextView::builder()
        .monospace(true)
        .editable(false)
        .left_margin(14)
        .right_margin(14)
        .top_margin(10)
        .bottom_margin(10)
        .build();
    view.buffer().set_text(text);
    body.append(
        &gtk::ScrolledWindow::builder()
            .child(&view)
            .vexpand(true)
            .build(),
    );
    body.upcast()
}

fn spreadsheet(tabs: Vec<sheet::Sheet>) -> gtk::Widget {
    let body = gtk::Box::new(Vertical, 8);
    body.add_css_class("report-preview");
    let bar = gtk::Box::new(Horizontal, 12);
    let names: Vec<_> = tabs.iter().map(|tab| tab.name.as_str()).collect();
    let select = gtk::DropDown::from_strings(&names);
    let note = wrapped(
        "Showing the first 10 rows. Save As includes every row.",
        "subtle",
    );
    bar.append(&select);
    bar.append(&note);
    body.append(&bar);
    let scroll = gtk::ScrolledWindow::builder()
        .vexpand(true)
        .overlay_scrolling(false)
        .build();
    body.append(&scroll);
    let display = move |picker: &gtk::DropDown| {
        let Some(tab) = tabs.get(picker.selected() as usize) else {
            return;
        };
        let grid = gtk::Grid::new();
        grid.add_css_class("monthly-table");
        for (y, row) in tab.rows.iter().enumerate() {
            for (x, text) in row.iter().enumerate() {
                let value = label(text, if y == 0 { "heading" } else { "body" });
                value.set_selectable(true);
                // Keep ordinary cells at their natural width. Ellipsizing
                // every cell lets GTK shrink a whole column to one glyph.
                if text.chars().count() > 32 {
                    value.set_width_chars(32);
                    value.set_ellipsize(gtk::pango::EllipsizeMode::Middle);
                    value.set_tooltip_text(Some(text));
                }
                grid.attach(&value, x as i32, y as i32, 1, 1);
            }
        }
        note.set_visible(tab.truncated);
        scroll.set_child(Some(&grid));
    };
    display(&select);
    select.connect_selected_notify(display);
    body.upcast()
}

fn pdf(file: &Arc<Artifact>, pages: u32) -> gtk::Widget {
    let body = gtk::Box::new(Vertical, 4);
    let bar = gtk::Box::new(Horizontal, 12);
    bar.set_halign(gtk::Align::Center);
    bar.set_margin_top(6);
    let previous = gtk::Button::builder()
        .icon_name("go-previous-symbolic")
        .tooltip_text("Previous page")
        .build();
    let next = gtk::Button::builder()
        .icon_name("go-next-symbolic")
        .tooltip_text("Next page")
        .build();
    let count = label("", "heading");
    bar.append(&previous);
    bar.append(&count);
    bar.append(&next);
    body.append(&bar);
    let scroll = gtk::ScrolledWindow::builder().vexpand(true).build();
    body.append(&scroll);
    let current = Rc::new(Cell::new(1u32));
    let show = glib::clone!(
        #[weak]
        previous,
        #[weak]
        next,
        #[strong]
        file,
        #[strong]
        current,
        move |page| {
            current.set(page);
            previous.set_sensitive(false);
            next.set_sensitive(false);
            count.set_text(&format!("Page {page} of {pages}"));
            scroll.set_child(Some(&gtk::Spinner::builder().spinning(true).build()));
            let (file, scroll) = (file.clone(), scroll.clone());
            glib::spawn_future_local(async move {
                let bytes = gio::spawn_blocking(move || file.render(page))
                    .await
                    .ok()
                    .flatten();
                let texture = bytes.and_then(|png| {
                    gtk::gdk::Texture::from_bytes(&glib::Bytes::from_owned(png)).ok()
                });
                if let Some(texture) = texture {
                    let picture = gtk::Picture::for_paintable(&texture);
                    picture.set_can_shrink(false);
                    scroll.set_child(Some(&picture));
                    scroll.vadjustment().set_value(0.);
                    previous.set_sensitive(page > 1);
                    next.set_sensitive(page < pages);
                } else {
                    scroll.set_child(Some(&notice(PDF_UNAVAILABLE)));
                }
            });
        }
    );
    show(1);
    previous.connect_clicked(glib::clone!(
        #[strong]
        current,
        #[strong]
        show,
        move |_| show(current.get() - 1)
    ));
    next.connect_clicked(move |_| show(current.get() + 1));
    body.upcast()
}
