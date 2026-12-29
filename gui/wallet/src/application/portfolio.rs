//! A desktop preference only. The CLI owns the terminal selection and
//! resolves the chosen fingerprint against the current database.

use adw::prelude::*;
use gtk::{gio, glib};
use std::{cell::Cell, fs, path::PathBuf};

type Key = (u32, u64);

pub(super) struct Preference {
    path: PathBuf,
    saved: Cell<Option<Key>>,
}

impl Preference {
    pub(super) fn local() -> Self {
        // A different home or a symlink to another data directory should
        // have its own preference. Only resolve the path, never open SQLite.
        let home = glib::home_dir().join(".hw");
        let directory = home.canonicalize().unwrap_or(home);
        let database = directory.join("portfolios.sqlite");
        let path = database.canonicalize().unwrap_or(database);
        let id = glib::compute_checksum_for_data(
            glib::ChecksumType::Sha256,
            path.as_os_str().as_encoded_bytes(),
        )
        .expect("GLib supports SHA-256");
        Self::load(
            glib::user_state_dir()
                .join("haskoin-wallet")
                .join(format!("portfolio-{id}")),
        )
    }

    pub(super) fn load(path: PathBuf) -> Self {
        let saved = fs::read_to_string(&path).ok().and_then(|text| {
            let (fingerprint, index) = text.trim_end().split_once(' ')?;
            if fingerprint.len() != 8 || !fingerprint.bytes().all(|b| b.is_ascii_hexdigit()) {
                return None;
            }
            Some((
                u32::from_str_radix(fingerprint, 16).ok()?,
                index.parse().ok()?,
            ))
        });
        Self {
            path,
            saved: Cell::new(saved),
        }
    }

    pub(super) fn selection(&self) -> Option<Key> {
        self.saved.get()
    }

    pub(super) fn remember(&self, key: Key) {
        if self.saved.replace(Some(key)) == Some(key) {
            return;
        }
        let (fingerprint, index) = key;
        let contents = format!("{fingerprint:08x} {index}\n");
        if fs::create_dir_all(self.path.parent().unwrap()).is_err()
            || gio::File::for_path(&self.path)
                .replace_contents(
                    contents.as_bytes(),
                    None,
                    false,
                    gio::FileCreateFlags::PRIVATE | gio::FileCreateFlags::REPLACE_DESTINATION,
                    gio::Cancellable::NONE,
                )
                .is_err()
        {
            eprintln!("Could not save the desktop portfolio selection.");
        }
    }
}

#[cfg(test)]
mod tests {
    use crate::test_support::{init, labels, portfolio_choices, sync::wait_for, widgets};
    use adw::prelude::*;
    use std::fs;

    // Choosing the second wallet must survive a restart with the first
    // active in the terminal, but never follow its index to a replacement.
    #[gtk::test]
    #[ignore = "requires an isolated display"]
    async fn the_desktop_remembers_a_fingerprint_and_asks_again_after_replacement() {
        init();
        let fake = portfolio_choices();
        let window = adw::ApplicationWindow::builder()
            .default_width(640)
            .default_height(480)
            .build();
        super::super::setup_test(&window, &fake);
        let first = "Local wallet data  ·  wallet0  ·  First";
        let second = "Local wallet data  ·  wallet1  ·  Second";
        wait_for(|| labels(&window).iter().any(|label| label == first)).await;
        let choice = widgets::<gtk::Button>(&window)
            .into_iter()
            .find(|b| b.action_name().as_deref() == Some("win.select-portfolio") && b.is_mapped())
            .expect("the other wallet appears on the overview");
        choice.emit_clicked();
        wait_for(|| labels(&window).iter().any(|label| label == second)).await;
        window.destroy();
        assert_eq!(
            fs::read_to_string(fake.directory.join("selection")).unwrap(),
            "000000ab 0\n"
        );

        let reopened = adw::ApplicationWindow::builder().build();
        super::super::setup_test(&reopened, &fake);
        wait_for(|| labels(&reopened).iter().any(|label| label == second)).await;
        fs::write(fake.directory.join("hw fixture.replaced"), "").unwrap();
        WidgetExt::activate_action(&reopened, "win.refresh", None).unwrap();
        wait_for(|| {
            labels(&reopened)
                .iter()
                .any(|label| label == "Choose portfolio")
        })
        .await;
        assert!(
            !labels(&reopened)
                .iter()
                .any(|label| label == first || label == second)
        );
        reopened.destroy();
    }
}
