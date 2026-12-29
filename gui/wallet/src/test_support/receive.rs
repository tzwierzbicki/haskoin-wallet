//! Run Receive against captured addresses, with pauses controlled by the tests.

use super::{directory_portfolio, init, labels, support::FakeHw, sync::wait_for, widgets};
use adw::prelude::*;
use gtk::glib;
use hw_client::Portfolio;
use std::{cell::Cell, fs, rc::Rc};

pub const ISSUED: &str = include_str!("../../../hw-client/tests/fixtures/receive.json");
const FIRST: &str = include_str!("../../../hw-client/tests/fixtures/receiving-first.json");

pub struct Fixture(FakeHw);

impl Fixture {
    pub fn new(default_account: &str, write_reply: &str, status: i32) -> Self {
        let fake = FakeHw::new(
            r#"
cd "$(dirname "$0")" || exit 90
if read -r line; then exit 90; fi
printf '%s\n' "$*" >> calls
paused() {
    left=500
    while test -e "$1.hold"; do
        test "$left" -gt 0 || exit 92
        left=$((left-1))
        sleep 0.01
    done
}
case "$*" in
    'showconfig --network --type --json') cat settings;;
    'addresses --in-wallet bc560f95 --in-portfolio 0 --network btc --type bip84 --max 1 --no-reverse --json')
        cat latest;;
    'addresses --in-wallet bc560f95 --in-portfolio 0 --network btc --type bip44 --max 1 --no-reverse --json')
        paused legacy
        echo '{"type":"addresses","groups":[]}'
        touch legacy.finished;;
    'addresses --in-wallet bc560f95 --in-portfolio 0 --network bch --type bip44 --max 1 --no-reverse --json')
        echo '{"type":"addresses","groups":[]}';;
    'receive --in-wallet bc560f95 --in-portfolio 0 --network btc --type bip84 --json')
        paused write
        cat write-reply
        exit "$(cat write-status)";;
    *) exit 91;;
esac"#,
        );
        let settings = format!(
            r#"{{"type":"showconfig","settings":[{{"key":"default-network","value":"btc"}},{{"key":"default-type","value":"{default_account}"}}]}}"#
        );
        for (name, content) in [
            ("settings", settings.as_str()),
            ("latest", FIRST),
            ("write-reply", write_reply),
            ("write-status", &status.to_string()),
        ] {
            fs::write(fake.directory.join(name), content).unwrap();
        }
        Self(fake)
    }

    pub fn hold(&self, stage: &str) {
        fs::write(self.0.directory.join(format!("{stage}.hold")), "").unwrap();
    }

    pub fn release(&self, stage: &str) {
        fs::remove_file(self.0.directory.join(format!("{stage}.hold"))).unwrap();
    }

    pub fn legacy_finished(&self) -> bool {
        self.0.directory.join("legacy.finished").exists()
    }

    pub fn calls(&self) -> String {
        fs::read_to_string(self.0.directory.join("calls")).unwrap_or_default()
    }

    pub async fn open(&self) -> Wallet {
        init();
        let window = adw::ApplicationWindow::builder()
            .default_width(800)
            .default_height(640)
            .build();
        window.present();
        let portfolio = Portfolio {
            wallet: 0,
            portfolio: 0,
            ..directory_portfolio()
        };
        let refreshes = Rc::new(Cell::new(0));
        let count = refreshes.clone();
        crate::screens::receive::present(&window, self.0.client(), &portfolio, None, move || {
            count.set(count.get() + 1);
        });
        wait_for(|| window.visible_dialog().is_some()).await;
        let dialog = window.visible_dialog().unwrap();
        assert_eq!(dialog.title(), "Receive");
        Wallet {
            window,
            dialog,
            refreshes,
        }
    }
}

pub struct Wallet {
    window: adw::ApplicationWindow,
    pub dialog: adw::Dialog,
    pub refreshes: Rc<Cell<u32>>,
}

impl Wallet {
    fn content(&self) -> gtk::Widget {
        self.dialog.child().unwrap()
    }

    pub fn has_label(&self, text: &str) -> bool {
        labels(&self.content()).iter().any(|label| label == text)
    }

    pub fn selectors(&self) -> [gtk::DropDown; 2] {
        widgets::<gtk::DropDown>(&self.content())
            .try_into()
            .unwrap()
    }

    pub fn create_button(&self) -> gtk::Button {
        widgets::<gtk::Button>(&self.content())
            .into_iter()
            .find(|button| button.label().as_deref() == Some("Create new address"))
            .unwrap()
    }

    pub fn copy_button(&self) -> Option<gtk::Button> {
        widgets::<gtk::Button>(&self.content())
            .into_iter()
            .find(|button| {
                button.is_sensitive()
                    && button.is_mapped()
                    && button.tooltip_text().as_deref() == Some("Copy address")
            })
    }

    pub async fn copy(&self) -> glib::GString {
        wait_for(|| self.copy_button().is_some()).await;
        let button = self.copy_button().unwrap();
        button.emit_clicked();
        button
            .clipboard()
            .read_text_future()
            .await
            .unwrap()
            .unwrap()
    }

    pub async fn close(&self) {
        let closed = Rc::new(Cell::new(false));
        let flag = closed.clone();
        self.dialog.connect_closed(move |_| flag.set(true));
        self.dialog.close();
        wait_for(|| closed.get() && self.window.visible_dialog().is_none()).await;
    }
}

impl Drop for Wallet {
    fn drop(&mut self) {
        self.window.destroy();
    }
}
