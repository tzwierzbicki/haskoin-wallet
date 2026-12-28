//! Run the window against the captured scan question, including a pending
//! payment sent again. The trace records calls, never a wallet reply.

use super::{init, labels, support::FakeHw, widgets};
use adw::prelude::*;
use gtk::glib;
use std::{fs, time::Duration};

pub struct Wallet {
    pub window: adw::ApplicationWindow,
    pub fake: FakeHw,
}

impl Wallet {
    pub async fn open() -> Self {
        init();
        let fake = FakeHw::new(
            r#"
cd "$(dirname "$0")" || exit 90
echo "$*" >> calls
case "$*" in
    'showconfig --unit --portfolio --host --json')
        echo '{"type":"showconfig","settings":[{"key":"unit","value":"sat"},{"key":"host-btc","value":"local"}],"activeportfolio":{"wallet":0,"portfolio":0}}';;
    'portfolios --json')
        echo '{"type":"portfolios","portfolios":[{"wallet":0,"portfolio":0,"name":"Scan test","description":"","active":true,"networks":[{"network":"btc","synced":false,"addresses":1,"balance":{"total":0,"spendable":0,"coins":0,"confirmed":0,"unconfirmed":0}}]}]}';;
    'sync --json --events')
        cat question >&2
        if read -r reply; then
            case "$reply" in
                *'"no"'*) cat declined;;
                *) exit 92;;
            esac
        else
            cat cancelled
        fi
        exit 1;;
    *) exit 91;;
esac"#,
        );
        for (name, contents) in [
            (
                "question",
                include_str!(
                    "../../../hw-client/tests/fixtures/sync-events/events-declined-after-sending.jsonl"
                ),
            ),
            (
                "declined",
                include_str!(
                    "../../../hw-client/tests/fixtures/sync-events/events-declined-after-sending.json"
                ),
            ),
            (
                "cancelled",
                include_str!("../../../hw-client/tests/fixtures/sync-events/events-cancelled.json"),
            ),
        ] {
            fs::write(fake.directory.join(name), contents).unwrap();
        }
        let window = adw::ApplicationWindow::builder()
            .default_width(800)
            .default_height(640)
            .build();
        crate::application::setup(&window, fake.client());
        let wallet = Self { window, fake };
        wallet.ready().await;
        wallet
    }

    pub async fn ready(&self) {
        wait_for(|| self.window.lookup_action("sync").unwrap().is_enabled()).await;
    }

    pub fn calls(&self) -> String {
        fs::read_to_string(self.fake.directory.join("calls")).unwrap()
    }

    pub async fn confirm(&self, answer: &str) {
        WidgetExt::activate_action(&self.window, "win.sync", None).unwrap();
        self.click(answer).await;
    }

    pub async fn question(&self) -> adw::Dialog {
        self.confirm("Sync").await;
        wait_for(|| {
            self.window
                .visible_dialog()
                .is_some_and(|d| labels(&d).iter().any(|s| s == "Keep looking?"))
        })
        .await;
        self.window.visible_dialog().unwrap()
    }

    pub async fn click(&self, answer: &str) {
        let button = || {
            self.window.visible_dialog().and_then(|d| {
                widgets::<gtk::Button>(&d)
                    .into_iter()
                    .find(|b| b.label().as_deref() == Some(answer) && b.is_mapped())
            })
        };
        wait_for(|| button().is_some()).await;
        button().unwrap().emit_clicked();
    }
}

impl Drop for Wallet {
    fn drop(&mut self) {
        self.window.destroy();
    }
}

async fn wait_for(done: impl Fn() -> bool) {
    for _ in 0..300 {
        if done() {
            return;
        }
        glib::timeout_future(Duration::from_millis(10)).await;
    }
    panic!("The sync window did not reach its expected state");
}
