//! The shortcuts dialog (Ctrl+?): every action of the window with its
//! keys, in the order of the screen.

use std::rc::Rc;

use adw::prelude::*;

use super::App;

const SECTIONS: [(&str, &[(&str, &str)]); 3] = [
    (
        "Wallet",
        &[
            ("New payment", "<Control>n"),
            ("Receive", "<Control>r"),
            ("Sync", "F5"),
            ("Switch portfolio", "<Control>p"),
            ("Show the summary", "<Control>1"),
        ],
    ),
    (
        "Transaction",
        &[
            ("Sign", "<Control><Shift>s"),
            ("Send a signed transaction", "<Control>Return"),
            ("Export for an offline computer", "<Control>e"),
            ("Bump the fee", "<Control>b"),
            ("Delete a pending transaction", "<Control>Delete"),
        ],
    ),
    (
        "Window",
        &[
            ("Search transactions", "<Control>f"),
            ("Show or hide the details", "<Control>i"),
            ("Show or hide the navigation", "F9"),
            ("Main menu", "F10"),
            ("Preferences", "<Control>comma"),
            ("Keyboard shortcuts", "<Control>question"),
            ("Quit", "<Control>q"),
        ],
    ),
];

/// Show the shortcuts dialog
pub fn present(app: &Rc<App>) {
    let dialog = adw::ShortcutsDialog::new();
    for (title, items) in SECTIONS {
        let section = adw::ShortcutsSection::new(Some(title));
        for (name, keys) in items {
            section.add(adw::ShortcutsItem::new(name, keys));
        }
        dialog.add(section);
    }
    dialog.present(Some(&app.window));
}
