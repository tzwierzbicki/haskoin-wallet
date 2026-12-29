use crate::test_support::{
    receive::{Fixture, ISSUED},
    sync::wait_for,
};
use adw::prelude::*;
use gtk::glib;
use std::time::Duration;

const LEGACY: &str = "addresses --in-wallet bc560f95 --in-portfolio 0 --network btc --type bip44 --max 1 --no-reverse --json";
const CREATE: &str =
    "receive --in-wallet bc560f95 --in-portfolio 0 --network btc --type bip84 --json";

#[gtk::test]
#[ignore = "requires an isolated display and clipboard"]
async fn opening_copying_changing_selectors_and_closing_issue_no_address() {
    let fake = Fixture::new("bip84", ISSUED, 0);
    let wallet = fake.open().await;
    wait_for(|| wallet.has_label("Latest address")).await;
    assert_eq!(
        wallet.copy().await,
        "bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc"
    );

    let [network, account] = wallet.selectors();
    account.set_selected(1 - account.selected());
    wait_for(|| wallet.has_label("No address yet")).await;
    assert!(fake.calls().lines().any(|line| line == LEGACY));
    assert!(wallet.copy_button().is_none());
    network.set_selected(1 - network.selected());
    wait_for(|| {
        fake.calls().lines().any(|line| {
            line == "addresses --in-wallet bc560f95 --in-portfolio 0 --network bch --type bip44 --max 1 --no-reverse --json"
        })
    })
    .await;

    wallet.close().await;
    assert!(
        !fake
            .calls()
            .lines()
            .any(|line| line.starts_with("receive "))
    );
    assert_eq!(wallet.refreshes.get(), 0);
}

#[gtk::test]
#[ignore = "requires an isolated display and clipboard"]
async fn an_earlier_empty_reply_does_not_replace_the_newer_accounts_address() {
    let fake = Fixture::new("bip44", ISSUED, 0);
    fake.hold("legacy");
    let wallet = fake.open().await;
    wait_for(|| fake.calls().lines().any(|line| line == LEGACY)).await;
    let [_, account] = wallet.selectors();
    account.set_selected(1 - account.selected());
    wait_for(|| wallet.has_label("bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc")).await;

    fake.release("legacy");
    wait_for(|| fake.legacy_finished()).await;
    // The process has written its reply. Give the main loop time to dispatch it.
    glib::timeout_future(Duration::from_millis(100)).await;
    assert!(!wallet.has_label("No address yet"));
    assert_eq!(
        wallet.copy().await,
        "bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc"
    );
    wallet.close().await;
}

#[gtk::test]
#[ignore = "requires an isolated display and clipboard"]
async fn rapid_activation_issues_one_address_and_copies_the_new_reply() {
    let fake = Fixture::new("bip84", ISSUED, 0);
    fake.hold("write");
    let wallet = fake.open().await;
    wait_for(|| wallet.has_label("Latest address")).await;
    let create = wallet.create_button();
    assert!(create.is_sensitive());
    create.emit_clicked();
    create.emit_clicked();
    wait_for(|| fake.calls().lines().any(|line| line == CREATE)).await;
    assert!(!create.is_sensitive());
    assert!(wallet.copy_button().is_none());

    fake.release("write");
    wait_for(|| wallet.has_label("New address")).await;
    assert_eq!(
        wallet.copy().await,
        "bc1qqdensnp26rdechmq669tjk4s2wsyjr04nw3mc2"
    );
    wallet.close().await;
    assert_eq!(
        fake.calls()
            .lines()
            .filter(|line| line.starts_with("receive "))
            .collect::<Vec<_>>(),
        [CREATE]
    );
    assert_eq!(wallet.refreshes.get(), 1);
}

#[gtk::test]
#[ignore = "requires an isolated display"]
async fn a_refused_or_unreadable_write_leaves_no_copy_target_and_is_never_repeated() {
    for (reply, code, explanation) in [
        (
            include_str!("../../../../hw-client/tests/fixtures/reasons/reason-databasebusy.json"),
            1,
            "The database is in use by another hw command; try again when it has finished",
        ),
        ("{}", 0, "Could not confirm the new address"),
    ] {
        let fake = Fixture::new("bip84", reply, code);
        let wallet = fake.open().await;
        wait_for(|| wallet.has_label("Latest address")).await;
        let create = wallet.create_button();
        create.emit_clicked();
        wait_for(|| wallet.dialog.can_close() && wallet.has_label(explanation)).await;
        assert!(wallet.copy_button().is_none());
        assert!(!wallet.has_label("bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc"));
        assert!(!create.is_sensitive());
        wallet.close().await;
        assert_eq!(
            fake.calls()
                .lines()
                .filter(|line| line.starts_with("receive "))
                .collect::<Vec<_>>(),
            [CREATE]
        );
        assert_eq!(wallet.refreshes.get(), 1);
    }
}
