//! Exercise creation through the real Addresses view in an offline portfolio.

use super::{init, support::FakeHw, sync::wait_for, widgets};
use adw::prelude::*;
use std::fs;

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
case "$*" in
    'showconfig --unit --host --json')
        echo '{"type":"showconfig","settings":[{"key":"unit","value":"sat"},{"key":"host-btc","value":"offline"}]}';;
    'showconfig --network --type --json') cat settings;;
    'portfolios --json')
        count=1
        if test -f empty; then count=0; fi
        if test -f issued; then count=3; fi
        echo '{"type":"portfolios","portfolios":[{"fingerprint":"bc560f95","wallet":0,"portfolio":0,"name":"Offline","description":"","active":true,"networks":[{"network":"btc","accounts":['"$(cat accounts)"'],"synced":false,"lastsync":null,"addresses":'"$count"',"balance":{"total":0,"coins":0,"spendable":0,"confirmed":0,"unconfirmed":0}}]}]}';;
    'addresses --in-wallet bc560f95 --in-portfolio 0 --network btc --json')
        if test -f issued; then cat after; else cat before; fi;;
    'addresses --in-wallet bc560f95 --in-portfolio 0 --network btc --change --json')
        echo '{"type":"addresses","groups":[]}';;
    'receive --in-wallet bc560f95 --in-portfolio 0 --network btc --type bip84 --json')
        if test "$(cat write-status)" = 0 && test ! -f missing; then touch issued; fi
        cat write-reply
        exit "$(cat write-status)";;
    *) exit 91;;
esac"#,
        );
        let settings = format!(
            r#"{{"type":"showconfig","settings":[{{"key":"default-network","value":"btc"}},{{"key":"default-type","value":"{default_account}"}}]}}"#
        );
        // A terminal issues /0/2 between the GUI receiving /0/1 and refreshing.
        let after = FIRST.replace(r#""external": 1"#, r#""external": 3"#).replace(
            r#""addresses": ["#,
            r#""addresses": [
                {"address":"bc1qcr37xen3a7xlk6c236r5glvp6vpp7ezaggy3dn","type":"bip84","derivation":"/0/2","index":2,"created":"2026-12-29T05:01:13Z","internal":false,"label":"Terminal","tags":[],"synced":false,"balance":{"coins":0,"confirmed":0,"received":0,"spendable":0,"total":0,"txs":0,"unconfirmed":0}},
                {"address":"bc1qqdensnp26rdechmq669tjk4s2wsyjr04nw3mc2","type":"bip84","derivation":"/0/1","index":1,"created":"2026-12-29T05:01:12Z","internal":false,"label":"","tags":[],"synced":false,"balance":{"coins":0,"confirmed":0,"received":0,"spendable":0,"total":0,"txs":0,"unconfirmed":0}},"#,
        );
        for (name, content) in [
            ("settings", settings.as_str()),
            ("accounts", r#"{"type":"bip44"},{"type":"bip84"}"#),
            ("before", FIRST),
            ("after", &after),
            ("write-reply", write_reply),
            ("write-status", &status.to_string()),
        ] {
            fs::write(fake.directory.join(name), content).unwrap();
        }
        Self(fake)
    }

    pub fn empty(&self) {
        fs::write(self.0.directory.join("empty"), "").unwrap();
        fs::write(
            self.0.directory.join("before"),
            r#"{"type":"addresses","groups":[]}"#,
        )
        .unwrap();
    }

    pub fn only_bip84(&self) {
        fs::write(self.0.directory.join("accounts"), r#"{"type":"bip84"}"#).unwrap();
    }

    pub fn omit_new_address(&self) {
        fs::write(self.0.directory.join("missing"), "").unwrap();
    }

    pub fn writes(&self) -> Vec<String> {
        fs::read_to_string(self.0.directory.join("calls"))
            .unwrap()
            .lines()
            .filter(|line| line.starts_with("receive "))
            .map(str::to_owned)
            .collect()
    }

    pub async fn open(&self) -> Wallet {
        self.open_at(800).await
    }

    pub async fn open_at(&self, width: i32) -> Wallet {
        init();
        let window = adw::ApplicationWindow::builder()
            .default_width(width)
            .default_height(640)
            .build();
        crate::application::setup_test(&window, &self.0);
        let wallet = Wallet { window };
        wallet.ready().await;
        let sidebar = widgets::<gtk::Button>(&wallet.window)
            .into_iter()
            .find(|b| {
                b.has_css_class("flat") && b.action_name().as_deref() == Some("win.addresses")
            })
            .expect("Offline Bitcoin network in the sidebar");
        sidebar.emit_clicked();
        wallet.ready().await;
        wait_for(|| wallet.new_address().is_mapped()).await;
        wallet
    }
}

pub struct Wallet {
    pub window: adw::ApplicationWindow,
}

impl Wallet {
    pub async fn ready(&self) {
        wait_for(|| self.window.lookup_action("edit").unwrap().is_enabled()).await;
    }

    pub fn new_address(&self) -> gtk::Button {
        widgets::<gtk::Button>(&self.window)
            .into_iter()
            .find(|b| {
                b.child()
                    .and_downcast::<adw::ButtonContent>()
                    .is_some_and(|c| c.label() == "New address")
            })
            .expect("New address in the Receiving list")
    }

    pub fn type_filter(&self) -> gtk::DropDown {
        widgets::<gtk::DropDown>(&self.window)
            .into_iter()
            .find(|d| {
                d.selected_item()
                    .and_downcast::<gtk::StringObject>()
                    .is_some_and(|s| s.string() == "All types")
            })
            .unwrap()
    }

    pub async fn choose_account(&self) -> adw::ToggleGroup {
        self.new_address().emit_clicked();
        let choice = || {
            widgets::<adw::ToggleGroup>(&self.window)
                .into_iter()
                .find(|g| g.is_mapped() && g.is_sensitive() && g.toggle_by_name("bip84").is_some())
        };
        wait_for(|| choice().is_some()).await;
        choice().unwrap()
    }
}

impl Drop for Wallet {
    fn drop(&mut self) {
        self.window.destroy();
    }
}
