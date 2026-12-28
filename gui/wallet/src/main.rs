//! Haskoin Wallet desktop application. Only hw-client runs wallet commands.

mod application;
mod format;
mod screens;
mod state;
#[cfg(test)]
mod test_support;

use adw::prelude::*;
use gtk::{gdk, glib};

fn main() -> glib::ExitCode {
    let application = adw::Application::builder()
        .application_id("com.haskoin.Wallet")
        .build();
    application.connect_startup(|_| load_style());
    application.connect_activate(|application| {
        if let Some(window) = application.active_window() {
            window.present();
        } else {
            application::open(application);
        }
    });
    application.run()
}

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
    add(include_str!("styles/wallet.css"));
    add(include_str!("styles/ledger.css"));
    add(include_str!("styles/balances.css"));
    add(include_str!("styles/activity.css"));
    let dark = add("");
    let styles = adw::StyleManager::default();
    let follow = move |styles: &adw::StyleManager| {
        let css = if styles.is_dark() {
            include_str!("styles/dark.css")
        } else {
            ""
        };
        dark.load_from_string(css);
    };
    follow(&styles);
    styles.connect_dark_notify(follow);
}
