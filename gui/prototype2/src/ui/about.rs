//! About: what the app is, in the about dialog of libadwaita

use std::rc::Rc;

use adw::prelude::*;

use super::App;

/// Show the about dialog
pub fn present(app: &Rc<App>) {
    let dialog = adw::AboutDialog::builder()
        .application_name("Haskoin Wallet")
        .developer_name("The hw developers")
        .version("Prototype 2, for hw 0.10.0")
        .comments(
            "A desktop app for hw, the wallet for Bitcoin and Bitcoin Cash. It runs hw and reads \
             its answers; the keys and the rules stay in hw.\n\nThis prototype shows invented data.",
        )
        .license_type(gtk::License::MitX11)
        .build();
    dialog.present(Some(&app.window));
}
