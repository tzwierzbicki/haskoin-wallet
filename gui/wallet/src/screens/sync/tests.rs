use crate::test_support::{labels, sync_dialog, widgets};
use adw::prelude::AdwDialogExt;

#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_partial_sync_keeps_the_successful_portfolio_beside_the_server_error() {
    let (view, content) = sync_dialog(
        1,
        include_bytes!("../../../../hw-client/tests/fixtures/reasons/partial-sync.json"),
    );
    assert_eq!(view.title(), "Sync partially complete");
    let text = labels(&content);
    assert!(text.iter().any(|s| s == "Bitcoin Cash"));
    assert!(text.iter().any(|s| s.contains("HTTP 502")));
    assert!(text.iter().any(|s| s == "Bitcoin"));
    assert!(
        text.iter()
            .any(|s| s == "wallet0  ·  portfolio0  ·  Block 800002")
    );
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_refused_chain_shows_the_explanation_without_offering_to_change_chains() {
    let (view, content) = sync_dialog(
        1,
        include_bytes!("../../../../hw-client/tests/fixtures/reasons/reason-otherchain.json"),
    );
    assert_eq!(view.title(), "No portfolios synced");
    let text = labels(&content);
    assert!(
        text.iter()
            .any(|s| s.ends_with("hw sync --network btc --new-chain"))
    );
    assert!(!text.iter().any(|s| s == "Synced"));
    assert!(widgets::<gtk::Button>(&content).is_empty());
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn both_portfolios_remain_visible_when_a_pending_payment_conflicts() {
    let (view, content) = sync_dialog(
        0,
        include_bytes!("../../../../hw-client/tests/fixtures/pending-sync.json"),
    );
    assert_eq!(view.title(), "Sync complete");
    let text = labels(&content);
    assert!(
        text.iter()
            .any(|s| s == "wallet0  ·  portfolio0  ·  Block 800002")
    );
    assert!(
        text.iter()
            .any(|s| s == "Pending transactions in conflict · 1")
    );
    assert!(
        text.iter()
            .any(|s| s == "wallet0  ·  portfolio1  ·  Block 800002")
    );
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn an_offline_network_is_skipped_without_a_failure() {
    let (view, content) = sync_dialog(
        0,
        include_bytes!("../../../../hw-client/tests/fixtures/sync-skipped.json"),
    );
    assert_eq!(view.title(), "Sync finished with skipped networks");
    let text = labels(&content);
    assert!(text.iter().any(|s| s == "Skipped"));
    assert!(text.iter().any(|s| s == "No server configured."));
    assert!(!text.iter().any(|s| s == "Sync incomplete"));
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_later_failure_keeps_the_earlier_success_on_the_same_network() {
    let (_, content) = sync_dialog(
        1,
        include_bytes!("../../../../hw-client/tests/fixtures/sync-overlap.json"),
    );
    let text = labels(&content);
    assert_eq!(text.iter().filter(|s| s.as_str() == "Bitcoin").count(), 2);
    assert!(text.iter().any(|s| s == "Sync incomplete"));
    assert!(
        text.iter()
            .any(|s| s == "wallet0  ·  portfolio0  ·  Block 800002")
    );
    assert!(!text.iter().any(|s| s.contains("portfolio1")));
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_payment_sent_again_without_a_listing_is_distinct_from_a_refused_payment() {
    let (_, content) = sync_dialog(
        1,
        include_bytes!("../../../../hw-client/tests/fixtures/sync-overlap.json"),
    );
    let text = labels(&content);
    assert!(text.windows(2).any(|pair| pair
        == [
            "Not sent again  ·  55555555",
            "The store refused the payment fee."
        ]));
    assert!(text.windows(2).any(|pair| pair
        == [
            "Sent again, not listed  ·  44444444",
            "The store has not listed the payment yet."
        ]));
}
