use crate::test_support::{labels, sync::Wallet, widgets};
use adw::prelude::*;

#[gtk::test]
#[ignore = "requires an isolated display"]
async fn cancelling_before_sync_starts_runs_only_the_initial_local_reads() {
    let wallet = Wallet::open().await;
    wallet.confirm("Cancel").await;
    wallet.ready().await;
    assert_eq!(
        wallet.calls(),
        "showconfig --unit --portfolio --host --json\nportfolios --json\n"
    );
}

#[gtk::test]
#[ignore = "requires an isolated display"]
async fn declining_after_a_resend_warns_about_the_payment_and_refreshes_only_once() {
    let wallet = Wallet::open().await;
    wallet.question().await;
    assert!(!wallet.window.lookup_action("sync").unwrap().is_enabled());
    wallet.click("No").await;
    wallet.ready().await;
    let result = wallet.window.visible_dialog().unwrap();
    assert_eq!(result.title(), "Declined");
    assert!(
        labels(&result)
            .iter()
            .any(|s| s.contains("may already have sent a pending payment"))
    );
    assert_eq!(
        wallet.calls(),
        "showconfig --unit --portfolio --host --json\nportfolios --json\nsync --json --events\nshowconfig --unit --portfolio --host --json\nportfolios --json\n"
    );
}

#[gtk::test]
#[ignore = "requires an isolated display"]
async fn closing_a_scan_question_ends_input_without_a_yes_or_no() {
    let wallet = Wallet::open().await;
    wallet.question().await.close();
    wallet.ready().await;
    assert_eq!(wallet.window.visible_dialog().unwrap().title(), "Cancelled");
}

#[gtk::test]
#[ignore = "requires an isolated display"]
async fn a_result_opens_without_selecting_the_explanation() {
    let wallet = Wallet::open().await;
    wallet.question().await;
    wallet.click("Stop").await;
    wallet.ready().await;
    let result = wallet.window.visible_dialog().unwrap();
    let message = widgets::<gtk::Label>(&result)
        .into_iter()
        .find(|label| {
            label
                .text()
                .starts_with("hw may already have saved changes.")
        })
        .unwrap();
    assert!(message.is_selectable());
    assert_eq!(message.selection_bounds(), None);
}

#[gtk::test]
#[ignore = "requires an isolated display"]
async fn stopping_at_a_question_waits_for_exit_before_refreshing() {
    let wallet = Wallet::open().await;
    wallet.question().await;
    wallet.click("Stop").await;
    wallet.ready().await;
    assert_eq!(
        wallet.window.visible_dialog().unwrap().title(),
        "Sync stopped"
    );
    assert!(wallet.calls().ends_with(
        "sync --json --events\nshowconfig --unit --portfolio --host --json\nportfolios --json\n"
    ));
}
