//! Drive shared directory actions through the real window, with no wallet.
use super::{
    init,
    support::{CONTACTS, FakeHw, TAGS},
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
    'portfolios --json') echo '{"type":"portfolios","portfolios":[]}';;
    'contacts --json') cat contacts;;
    'tags --json') cat tags;;
    'tag --lock-coins --json -- sales')
        echo '{"type":"tags","tags":[{"addresses":1,"color":null,"contacts":0,"lockscoins":true,"name":"sales","txs":0}]}' > tags
        echo 'A pending payment can no longer be signed.' >&2
        cat tags;;
    'deletecontact --network=btc --yes --json -- 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU')
        echo '{"type":"contacts","groups":[]}' > contacts
        echo '{"type":"contactdeleted"';;
    'renametag --json -- sales utilities')
        echo '{"type":"error","error":"Tag <utilities> already exists."}'
        exit 1;;
    *) exit 91;;
esac"#,
        );
        fs::write(fake.directory.join("contacts"), CONTACTS).unwrap();
        fs::write(fake.directory.join("tags"), TAGS).unwrap();
        let window = adw::ApplicationWindow::builder()
            .default_width(900)
            .default_height(640)
            .build();
        crate::application::setup_test(&window, &fake);
        let wallet = Self { window, fake };
        wallet.ready().await;
        WidgetExt::activate_action(&wallet.window, page, None).unwrap();
        wallet.ready().await;
        wallet
    }

    pub async fn ready(&self) {
        wait_for(|| self.window.lookup_action("edit").unwrap().is_enabled()).await;
    }

    pub fn calls(&self) -> String {
        fs::read_to_string(self.fake.directory.join("calls")).unwrap()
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
