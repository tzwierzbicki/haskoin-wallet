//! Haskoin Wallet: a desktop app for hw. This third prototype shows the
//! screens with invented data in the look of accounting software; it does
//! not run hw yet. See README.md, and ../design.md for the decisions
//! shared by the prototypes.

#[path = "../../prototype2/src/figures.rs"]
mod figures;
#[path = "../../prototype2/src/format.rs"]
mod format;
#[path = "../../prototype2/src/mock.rs"]
mod mock;
#[path = "../../prototype2/src/model.rs"]
mod model;
#[path = "../../prototype2/src/report.rs"]
mod report;
mod ui;

use adw::prelude::*;
use gtk::{gdk, glib};

fn main() -> glib::ExitCode {
    let application = adw::Application::builder()
        .application_id("com.haskoin.Wallet.Prototype3")
        .build();
    application.connect_startup(|_| load_style());
    application.connect_activate(|application| {
        let app = ui::build(application);
        if let Some(dir) = std::env::var_os("HW_GUI_SCREENSHOTS") {
            ui::screenshots::tour(app.clone(), dir.into());
        }
        app.window.present();
    });
    application.run()
}

/// The style of the app, over the one of libadwaita, and its colours for
/// the dark style while libadwaita shows it
fn load_style() {
    let Some(display) = gdk::Display::default() else {
        return;
    };
    let add = |css: &str| {
        let provider = gtk::CssProvider::new();
        provider.load_from_string(css);
        gtk::style_context_add_provider_for_display(
            &display,
            &provider,
            gtk::STYLE_PROVIDER_PRIORITY_APPLICATION,
        );
        provider
    };
    add(include_str!("style.css"));
    add(include_str!("ledger.css"));
    add(include_str!("payment.css"));
    let dark = add("");
    let styles = adw::StyleManager::default();
    let follow = move |styles: &adw::StyleManager| {
        let css = if styles.is_dark() {
            include_str!("style-dark.css")
        } else {
            ""
        };
        dark.load_from_string(css);
    };
    follow(&styles);
    styles.connect_dark_notify(follow);
}
