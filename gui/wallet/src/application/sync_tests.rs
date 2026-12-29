use crate::test_support::{labels, sync::Wallet, widgets};
use adw::prelude::*;

// A completed sync keeps its warning beside the age until new progress takes over.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn a_successful_sync_shows_its_age_without_hiding_payment_warnings() {
    let wallet = Wallet::open().await;
    wallet.sync_with_conflict().await;
    assert!(
        labels(&wallet.window)
            .iter()
            .any(|s| s == "Synced just now  ·  Review pending payments")
    );
    let report = wallet.details().await;
    assert_eq!(report.title(), "Sync complete");
    report.close();
    wallet.reading_balances().await;
    assert!(
        !labels(&wallet.window)
            .iter()
            .any(|s| s.starts_with("Synced just now"))
    );
    wallet.finish().await;
    assert!(
        labels(&wallet.window)
            .iter()
            .any(|s| s == "Sync partially complete")
    );
}

#[gtk::test]
#[ignore = "requires an isolated display"]
async fn the_wallet_label_returns_after_sync_even_with_a_saved_report() {
    let wallet = Wallet::open().await;
    let caption = || {
        widgets::<gtk::Label>(&wallet.window).iter().any(|label| {
            label.is_mapped() && label.text() == "Local wallet data  ·  wallet0  ·  Scan test"
        })
    };
    assert!(caption());
    wallet.reading_balances().await;
    assert!(!caption());
    wallet.finish().await;
    assert!(caption());
    assert_eq!(wallet.details().await.title(), "Sync partially complete");
}

#[gtk::test]
#[ignore = "requires an isolated display"]
async fn one_click_runs_sync_in_the_footer_without_blocking_local_reads() {
    let wallet = Wallet::open().await;
    wallet.reading_balances().await;
    assert!(wallet.window.visible_dialog().is_none());
    assert!(wallet.window.lookup_action("refresh").unwrap().is_enabled());
    assert!(!wallet.window.lookup_action("sync").unwrap().is_enabled());
    assert!(
        labels(&wallet.window)
            .iter()
            .any(|s| s.contains("12 of 40 addresses"))
    );
    let bar = widgets::<gtk::ProgressBar>(&wallet.window)
        .into_iter()
        .find(|b| b.is_mapped())
        .unwrap();
    assert_eq!(bar.fraction(), 0.3); // 12 of 40 addresses in this step.
    wallet.start();
    wallet.finish().await;
    assert_eq!(wallet.calls().matches("sync --json --events").count(), 1);
    assert!(!bar.is_visible());
}

#[gtk::test]
#[ignore = "requires an isolated display"]
async fn closing_details_lets_sync_finish_and_keeps_partial_results_available() {
    let wallet = Wallet::open().await;
    wallet.reading_balances().await;
    let progress = wallet.details().await;
    assert!(labels(&progress).iter().any(|s| s == "12 of 40 addresses"));
    progress.close();
    wallet.finish().await;
    assert!(wallet.window.visible_dialog().is_none());
    assert!(
        labels(&wallet.window)
            .iter()
            .any(|s| s.contains("Sync partially complete"))
    );
    let result = wallet.details().await;
    assert!(labels(&result).iter().any(|s| s.contains("HTTP 502")));
    assert!(labels(&result).iter().any(|s| s.contains("Block 800002")));
}

#[gtk::test]
#[ignore = "requires an isolated display"]
async fn stop_replaces_sync_in_the_footer_only_while_sync_is_running() {
    let wallet = Wallet::open().await;
    let footer = widgets::<gtk::Box>(&wallet.window)
        .into_iter()
        .find(|widget| widget.has_css_class("status-strip"))
        .unwrap();
    let controls = || {
        widgets::<gtk::Button>(&footer)
            .into_iter()
            .filter(WidgetExt::is_mapped)
            .filter_map(|button| button.label())
            .collect::<Vec<_>>()
    };
    assert_eq!(controls(), ["Sync", "Coin", "bit", "sat"]);
    wallet.reading_balances().await;
    assert_eq!(controls(), ["Details", "Stop", "Coin", "bit", "sat"]);
    wallet.finish().await;
    assert_eq!(controls(), ["Details", "Sync", "Coin", "bit", "sat"]);
}

#[gtk::test]
#[ignore = "requires an isolated display"]
async fn stop_in_the_footer_interrupts_a_run_without_opening_a_dialog() {
    let wallet = Wallet::open().await;
    wallet.reading_balances().await;
    wallet.click("Stop").await;
    wallet.ready().await;
    assert!(wallet.window.visible_dialog().is_none());
    assert!(labels(&wallet.window).iter().any(|s| s == "Sync stopped"));
}

#[gtk::test]
#[ignore = "requires an isolated display"]
async fn declining_after_a_resend_warns_about_the_payment_and_refreshes_only_once() {
    let wallet = Wallet::open().await;
    wallet.question().await;
    assert!(!wallet.window.lookup_action("sync").unwrap().is_enabled());
    wallet.click("No").await;
    wallet.ready().await;
    assert!(
        labels(&wallet.window)
            .iter()
            .any(|s| s.contains("A payment may have been sent again"))
    );
    let result = wallet.details().await;
    assert_eq!(result.title(), "Declined");
    assert!(
        labels(&result)
            .iter()
            .any(|s| s.contains("may already have sent a pending payment"))
    );
    assert_eq!(
        wallet.calls(),
        "showconfig --unit --host --json\nportfolios --json\nsync --json --events\nshowconfig --unit --host --json\nportfolios --json\n"
    );
}

#[gtk::test]
#[ignore = "requires an isolated display"]
async fn closing_a_scan_question_ends_input_without_a_yes_or_no() {
    let wallet = Wallet::open().await;
    wallet.question().await.close();
    wallet.ready().await;
    assert_eq!(wallet.details().await.title(), "Cancelled");
}

#[gtk::test]
#[ignore = "requires an isolated display"]
async fn a_result_opens_without_selecting_the_explanation() {
    let wallet = Wallet::open().await;
    wallet.question().await;
    wallet.click("Stop").await;
    wallet.ready().await;
    let result = wallet.details().await;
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
    assert_eq!(wallet.details().await.title(), "Sync stopped");
    assert!(
        wallet.calls().ends_with(
            "sync --json --events\nshowconfig --unit --host --json\nportfolios --json\n"
        )
    );
}
