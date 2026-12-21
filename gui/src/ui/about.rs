//! About: the logo of hw in large, and what the app is

use std::rc::Rc;

use adw::prelude::*;

use super::App;
use super::widgets::{label, logo, vbox};

pub fn present(app: &Rc<App>) {
    let mark = logo(18);
    mark.set_halign(gtk::Align::Center);
    mark.add_css_class("about-logo");
    let centred = |text: &str, classes: &[&str]| {
        let line = label(text, classes);
        line.set_xalign(0.5);
        line.set_justify(gtk::Justification::Center);
        line.set_wrap(true);
        line
    };
    let content = vbox(8);
    content.set_margin_top(12);
    content.set_margin_bottom(32);
    content.set_margin_start(32);
    content.set_margin_end(32);
    content.append(&mark);
    content.append(&centred("Haskoin Wallet", &["title-1", "about-name"]));
    content.append(&centred("Prototype 0.1 for hw 0.10.0", &["dim-label"]));
    content.append(&centred(
        "A desktop app for hw, the wallet for Bitcoin and Bitcoin Cash. It runs hw and reads its answers; the keys and the rules stay in hw.",
        &["about-text"],
    ));
    content.append(&centred(
        "The logo is the name hw as a computer stores it: the bits of h (0x68) and w (0x77). This prototype shows invented data.",
        &["caption", "dim-label"],
    ));
    content.append(&centred("MIT License", &["caption", "dim-label"]));
    let view = adw::ToolbarView::new();
    view.add_top_bar(&adw::HeaderBar::new());
    view.set_content(Some(&content));
    let dialog = adw::Dialog::builder()
        .title("About Haskoin Wallet")
        .content_width(420)
        .child(&view)
        .build();
    dialog.present(Some(&app.window));
}
