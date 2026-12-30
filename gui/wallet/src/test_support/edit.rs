//! Drive record edits through the real window with synthetic wallet data.
use super::{
    init,
    support::{BALANCES, COINS, CONTACTS, FakeHw, HISTORY, PENDING, TAGS, UNSYNCED_ADDRESSES},
    sync::wait_for,
    widgets,
};
use adw::prelude::*;
use std::fs;

pub struct Wallet {
    pub window: adw::ApplicationWindow,
    fake: FakeHw,
}

impl Wallet {
    pub async fn open(page: &str) -> Self {
        init();
        let fake = FakeHw::new(
            r#"
cd "$(dirname "$0")" || exit 90
echo "$*" >> calls
case "$*" in
    'showconfig --unit --host --json')
        echo '{"type":"showconfig","settings":[{"key":"unit","value":"sat"},{"key":"host-btc","value":"offline"}]}';;
    'portfolios --json')
        if test -f addresses; then
            echo '{"type":"portfolios","portfolios":[{"fingerprint":"bc560f95","wallet":1,"portfolio":2,"name":"portfolio2","description":"","active":true,"networks":[{"network":"btc","synced":false,"lastsync":null,"addresses":1,"balance":{"total":0,"coins":0,"spendable":0,"confirmed":0,"unconfirmed":0}}]}]}'
        elif test -f coins; then
            echo '{"type":"portfolios","portfolios":[{"fingerprint":"bc560f95","wallet":1,"portfolio":2,"name":"portfolio2","description":"","active":true,"networks":[{"network":"btc","synced":true,"lastsync":{"block":"0000000000000000000000000000000000000000000000000000000000000001","height":800002,"time":"2023-11-14T22:30:00Z","blocktime":"2023-11-14T22:13:20Z"},"addresses":2,"balance":{"total":59000,"coins":3,"spendable":7000,"confirmed":52000,"unconfirmed":7000}}]}]}'
        else
            echo '{"type":"portfolios","portfolios":[]}'
        fi;;
    'balances --in-wallet bc560f95 --in-portfolio 2 --json') cat balances;;
    'pendingtxs --in-wallet bc560f95 --in-portfolio 2 --json') cat pending;;
    'txs --in-wallet bc560f95 --in-portfolio 2 --network btc --max 6 --json') cat history;;
    'coins --in-wallet bc560f95 --in-portfolio 2 --network btc --json') cat coins;;
    'unlockcoin --in-wallet bc560f95 --in-portfolio 2 --network=btc --json -- 0000000000000000000000000000000000000000000000000000000000000004:0')
        sed -i 's/"lock": "user"/"lock": "tag"/' coins
        echo '{"type":"coin","account":{"wallet":1,"portfolio":2,"network":"btc","type":"bip44"},"coin":{"outpoint":{"txid":"0000000000000000000000000000000000000000000000000000000000000004","index":0},"address":"1BoatSLRHtKNngkdXEeobR76b53LETtpyT","value":2000,"block":{"height":800001,"position":1},"confirmations":2,"lock":"tag","lockedby":null,"spendable":false,"immature":false,"txlabel":"Savings deposit","addresslabel":"Reserve","addresstags":[{"name":"reserve","color":"blue"}],"change":false,"path":"/0/1","type":"bip44","time":"2023-11-14T22:12:20Z"}}';;
    'addresses --in-wallet bc560f95 --in-portfolio 2 --network btc --json') cat addresses;;
    'addresses --in-wallet bc560f95 --in-portfolio 2 --network btc --change --json')
        echo '{"type":"addresses","groups":[]}';;
    'label --in-wallet bc560f95 --in-portfolio 2 --network=btc --json -- bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc Spring invoice')
        sed -i 's/Invoice 17/Spring invoice/' addresses
        echo '{"type":"address"';;
    'tag --in-wallet bc560f95 --in-portfolio 2 --network=btc --json -- bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc utilities')
        sed -i 's/"sales","color":null}/"sales","color":null},{"name":"utilities","color":null}/' addresses
        echo '{"type":"address","account":{"network":"btc","portfolio":2,"type":"bip84","wallet":1},"address":{"address":"bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc","type":"bip84","index":0,"derivation":"/0/0","internal":false,"created":"2023-11-16T08:18:00Z","label":"Invoice 17","tags":[{"name":"sales","color":null},{"name":"utilities","color":null}],"synced":false,"balance":{"txs":0,"coins":0,"received":0,"total":0,"spendable":0,"confirmed":0,"unconfirmed":0}}}';;
    'untag --in-wallet bc560f95 --in-portfolio 2 --network=btc --json -- bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc sales')
        echo '{"type":"error","error":"Cannot remove <sales>."}'
        exit 1;;
    'contacts --json') cat contacts;;
    'label --contact --network=btc --json -- 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU '*)
        test "$#" = 7 || exit 90
        case "$7" in 'Rent office'|'') ;; *) exit 90;; esac
        sed -i "s/Landlord/$7/" contacts
        printf '{"type":"contact","network":"btc","contact":{"address":"1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU","created":"2026-12-26T16:57:01Z","label":"%s","tags":[{"name":"utilities","color":null}]}}\n' "$7";;
    'tag --contact --network=btc --json -- 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU sales'|\
    'untag --contact --network=btc --json -- 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU utilities')
        case "$1" in
            tag) assigned='[{"name":"sales","color":null},{"name":"utilities","color":null}]';;
            untag) assigned='[]';;
        esac
        contact='{"address":"1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU","created":"2026-12-26T16:57:01Z","label":"Landlord","tags":'"$assigned"'}'
        printf '{"type":"contacts","groups":[{"network":"btc","contacts":[%s]}]}\n' "$contact" > contacts
        printf '{"type":"contact","network":"btc","contact":%s}\n' "$contact";;
    'tags --json') cat tags;;
    'tag --lock-coins --json -- sales')
        echo '{"type":"tags","tags":[{"addresses":1,"color":null,"contacts":0,"lockscoins":true,"name":"sales","txs":0}]}' > tags
        echo 'A pending payment can no longer be signed.' >&2
        cat tags;;
    'tag --color=blue --json -- sales')
        echo '{"type":"tags","tags":[{"addresses":1,"color":"blue","contacts":0,"lockscoins":false,"name":"sales","txs":0}]}' > tags
        cat tags;;
    'tag --color=none --json -- sales'|'tag --unlock-coins --json -- sales')
        echo '{"type":"tags","tags":[{"addresses":1,"color":null,"contacts":0,"lockscoins":false,"name":"sales","txs":0}]}' > tags
        cat tags;;
    'deletetag --yes --json -- sales')
        echo '{"type":"tags","tags":[{"addresses":0,"color":null,"contacts":1,"lockscoins":false,"name":"utilities","txs":0}]}' > tags
        echo '{"type":"tagdeleted","tag":{"addresses":1,"color":null,"contacts":0,"lockscoins":false,"name":"sales","txs":0}}';;
    'deletecontact --network=btc --yes --json -- 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU')
        echo '{"type":"contacts","groups":[]}' > contacts
        echo '{"type":"contactdeleted"';;
    'renametag --json -- sales utilities')
        echo '{"type":"error","error":"Tag <utilities> already exists."}'
        exit 1;;
    'renametag --json -- sales wages')
        echo '{"type":"tags","tags":[{"addresses":0,"color":null,"contacts":1,"lockscoins":false,"name":"utilities","txs":0},{"addresses":1,"color":null,"contacts":0,"lockscoins":false,"name":"wages","txs":0}]}' > tags
        echo '{"type":"tagrenamed","from":"sales","tag":{"addresses":1,"color":null,"contacts":0,"lockscoins":false,"name":"wages","txs":0}}';;
    *) exit 91;;
esac"#,
        );
        fs::write(fake.directory.join("contacts"), CONTACTS).unwrap();
        fs::write(fake.directory.join("tags"), TAGS).unwrap();
        let target = match page {
            "win.addresses" => {
                fs::write(fake.directory.join("addresses"), UNSYNCED_ADDRESSES).unwrap();
                Some("btc".to_variant())
            }
            "win.coins" => {
                // Reserve has both a manual lock and a tag lock. The manual lock takes precedence.
                let coins = COINS.replace(r#""lock": "tag""#, r#""lock": "user""#);
                let balances = BALANCES
                    .replacen(r#""lockedbyuser": 0"#, r#""lockedbyuser": 2000"#, 1)
                    .replace(r#""lockedbytag": 2000"#, r#""lockedbytag": 0"#);
                for (file, contents) in [
                    ("coins", coins.as_str()),
                    ("balances", balances.as_str()),
                    ("pending", PENDING),
                    ("history", HISTORY),
                ] {
                    fs::write(fake.directory.join(file), contents).unwrap();
                }
                Some(("btc", "all").to_variant())
            }
            _ => None,
        };
        let window = adw::ApplicationWindow::builder()
            .default_width(900)
            .default_height(640)
            .build();
        crate::application::setup_test(&window, &fake);
        let wallet = Self { window, fake };
        wallet.ready().await;
        WidgetExt::activate_action(&wallet.window, page, target.as_ref()).unwrap();
        wallet.ready().await;
        wallet
    }

    pub async fn ready(&self) {
        wait_for(|| self.window.lookup_action("edit").unwrap().is_enabled()).await;
    }

    pub fn calls(&self) -> String {
        fs::read_to_string(self.fake.directory.join("calls")).unwrap()
    }

    pub fn tag_writes(&self) -> Vec<String> {
        self.calls()
            .lines()
            .filter(|call| call.starts_with("tag "))
            .map(str::to_owned)
            .collect()
    }

    pub fn select_coin(&self, index: u32) {
        widgets::<gtk::ColumnView>(&self.window)[0]
            .model()
            .and_downcast::<gtk::SingleSelection>()
            .unwrap()
            .set_selected(index);
    }

    pub fn set_tags(&self, reply: &str) {
        fs::write(self.fake.directory.join("tags"), reply).unwrap();
    }

    pub fn lock_sales(&self) {
        self.set_tags(&TAGS.replacen("\"lockscoins\": false", "\"lockscoins\": true", 1));
    }

    pub async fn removal_confirmation(&self, pane: &gtk::Widget) -> gtk::Button {
        Self::icon(pane, "Remove tag sales").emit_clicked();
        wait_for(|| {
            widgets::<gtk::Button>(pane)
                .iter()
                .any(|b| b.label().as_deref() == Some("Remove tag") && b.is_mapped())
        })
        .await;
        assert!(self.window.visible_dialog().is_none());
        assert!(!self.calls().contains("untag "));
        Self::button(pane, "Remove tag")
    }

    pub async fn lock_confirmation(&self, pane: &gtk::Widget, action: &str) -> gtk::Button {
        widgets::<gtk::Switch>(pane)[0].emit_activate();
        wait_for(|| {
            widgets::<gtk::Button>(pane)
                .iter()
                .any(|b| b.label().as_deref() == Some(action) && b.is_mapped())
        })
        .await;
        assert!(self.window.visible_dialog().is_none());
        assert!(self.tag_writes().is_empty());
        assert!(!self.calls().contains("lockcoin "));
        Self::button(pane, action)
    }

    pub fn swatch(&self, colour: &str) -> gtk::ToggleButton {
        Self::icon(&self.window, colour).downcast().unwrap()
    }

    pub async fn rename_tag(&self) -> gtk::Entry {
        self.edit_heading("Rename tag").await
    }

    pub async fn edit_heading(&self, tooltip: &str) -> gtk::Entry {
        let pane = self.inspector().await;
        let header = widgets::<gtk::Box>(&pane)
            .into_iter()
            .find(|b| b.has_css_class("ledger-inspector-hero"))
            .unwrap();
        Self::icon(&header, tooltip).emit_clicked();
        assert!(self.window.visible_dialog().is_none());
        let entry = widgets::<gtk::Entry>(&header).remove(0);
        wait_for(|| entry.is_mapped()).await;
        entry
    }

    pub async fn detail_name(&self) -> gtk::glib::GString {
        let name = widgets::<gtk::Label>(&self.window)
            .into_iter()
            .find(|l| l.has_css_class("ledger-inspector-description"))
            .unwrap();
        wait_for(|| name.is_mapped()).await;
        name.text()
    }

    pub async fn form(&self, action: &str) -> gtk::Widget {
        widgets::<gtk::Button>(&self.window)
            .into_iter()
            .find(|b| {
                b.action_name().as_deref() == Some("win.edit")
                    && b.action_target_value().as_ref().and_then(|v| v.str()) == Some(action)
            })
            .unwrap()
            .emit_clicked();
        wait_for(|| self.window.visible_dialog().is_some_and(|d| d.is_mapped())).await;
        self.window.visible_dialog().unwrap().child().unwrap()
    }

    pub async fn inspector(&self) -> gtk::Widget {
        let details = widgets::<gtk::Button>(&self.window)
            .into_iter()
            .find(|b| b.has_css_class("ledger-details-button"))
            .unwrap();
        wait_for(|| details.is_mapped()).await;
        details.emit_clicked();
        self.visible_inspector().await
    }

    pub async fn visible_inspector(&self) -> gtk::Widget {
        let inspector = widgets::<gtk::Box>(&self.window)
            .into_iter()
            .find(|b| b.has_css_class("ledger-inspector"))
            .unwrap();
        wait_for(|| inspector.is_mapped()).await;
        inspector.upcast()
    }

    pub fn icon(root: &impl IsA<gtk::Widget>, title: &str) -> gtk::Button {
        widgets::<gtk::Button>(root)
            .into_iter()
            .find(|b| b.tooltip_text().as_deref() == Some(title))
            .unwrap()
    }

    pub fn button(form: &gtk::Widget, title: &str) -> gtk::Button {
        widgets::<gtk::Button>(form)
            .into_iter()
            .find(|b| b.label().as_deref() == Some(title))
            .unwrap()
    }
}

impl Drop for Wallet {
    fn drop(&mut self) {
        self.window.destroy();
    }
}
