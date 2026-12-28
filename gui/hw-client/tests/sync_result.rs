use hw_client::{Error, Reason, SyncResult};
use serde_json::{Value, json};

// The pending and reasons examples are captures from hw's workflow tests.
// The overlap and skipped examples combine supported response fields.
const SUCCESS: &[u8] = include_bytes!("fixtures/pending-sync.json");
const OVERLAP: &[u8] = include_bytes!("fixtures/sync-overlap.json");
const SKIPPED: &[u8] = include_bytes!("fixtures/sync-skipped.json");
const ALL_FAILED: &[u8] = include_bytes!("fixtures/reasons/reason-otherchain.json");

#[test]
fn a_successful_sync_keeps_each_portfolio_on_the_same_network() {
    let result = SyncResult::decode(Some(0), SUCCESS).unwrap();
    let scopes: Vec<_> = result
        .synced
        .iter()
        .map(|pool| {
            (
                pool.wallet,
                pool.portfolio,
                pool.network.as_str(),
                pool.best_height,
            )
        })
        .collect();
    assert_eq!(scopes, [(0, 0, "btc", 800_002), (0, 1, "btc", 800_002)]);
    assert!(result.failed.is_empty());
    assert_eq!(result.synced[0].conflicted, 1);
    assert_eq!(result.synced[1].conflicted, 0);
}

#[test]
fn a_later_failure_can_share_the_network_of_a_synced_pool() {
    let result = SyncResult::decode(Some(1), OVERLAP).unwrap();
    assert_eq!(result.synced.len(), 1);
    assert_eq!(result.synced[0].network, "btc");
    assert_eq!(result.synced[0].wallet, 0);
    assert_eq!(result.synced[0].portfolio, 0);
    assert_eq!(result.failed.len(), 1);
    assert_eq!(result.failed[0].network(), "btc");
    assert_eq!(result.failed[0].reason(), Some(Reason::ServerDown));
    assert_eq!(result.skipped, ["bch"]);
}

#[test]
fn a_sync_with_no_server_for_one_network_can_succeed() {
    let result = SyncResult::decode(Some(0), SKIPPED).unwrap();
    assert_eq!(result.synced.len(), 1);
    assert_eq!(result.synced[0].network, "btc");
    assert_eq!(result.skipped, ["bch"]);
    assert!(result.failed.is_empty());
}

#[test]
fn the_sync_result_keeps_each_kind_of_rebroadcast_issue() {
    let result = SyncResult::decode(Some(1), OVERLAP).unwrap();
    let pool = &result.synced[0];
    let [unlisted] = pool.not_listed.as_slice() else {
        panic!("Expected one transaction sent again but unlisted");
    };
    assert_eq!(
        unlisted.txid,
        "4444444444444444444444444444444444444444444444444444444444444444"
    );
    assert_eq!(
        unlisted.message(),
        "The store has not listed the payment yet."
    );
    let [refused] = pool.not_published.as_slice() else {
        panic!("Expected one transaction refused by the store");
    };
    assert_eq!(
        refused.txid,
        "5555555555555555555555555555555555555555555555555555555555555555"
    );
    assert_eq!(refused.message(), "The store refused the payment fee.");
    assert_eq!(pool.rebroadcast, 1);
    assert_eq!(
        format!("{result:?}"),
        "SyncResult { synced: 1, failed: 1, skipped: 1, contacts_held: 1 }"
    );
}

#[test]
fn the_sync_result_keeps_moved_locks_and_counts_held_contacts() {
    let result = SyncResult::decode(Some(1), OVERLAP).unwrap();
    let pool = &result.synced[0];
    assert_eq!(pool.coin_updates, 1);
    assert_eq!(pool.tx_updates, 3);
    assert_eq!(pool.discovered, 2);
    assert_eq!(result.contacts_held, 1);
    let [moved] = pool.locks_moved.as_slice() else {
        panic!("Expected one moved lock");
    };
    assert_eq!(moved.from.index, 0);
    assert_eq!(
        moved.from.txid,
        "2222222222222222222222222222222222222222222222222222222222222222"
    );
    assert_eq!(moved.to.index, 1);
    assert_eq!(
        moved.to.txid,
        "3333333333333333333333333333333333333333333333333333333333333333"
    );
}

#[test]
fn new_coins_with_tokens_keep_their_individual_values() {
    let mut json: Value = serde_json::from_slice(SKIPPED).unwrap();
    json["notserved"] = json!(["btc"]);
    json["syncres"][0]["network"] = json!("bch");
    json["syncres"][0]["tokencoins"] = json!([1500, 2500]);
    let result = SyncResult::decode(Some(0), &serde_json::to_vec(&json).unwrap()).unwrap();
    assert_eq!(result.synced[0].token_coins, [1500, 2500]);
}

#[test]
fn a_sync_that_failed_on_every_attempted_network_keeps_the_network_failure() {
    let result = SyncResult::decode(Some(1), ALL_FAILED).unwrap();
    assert!(result.synced.is_empty());
    assert_eq!(result.failed.len(), 1);
    assert_eq!(result.failed[0].network(), "btc");
    assert_eq!(result.failed[0].reason(), Some(Reason::OtherChain));
}

#[test]
fn an_outage_reported_as_a_top_level_error_keeps_the_network() {
    let json = include_bytes!("fixtures/reasons/partial-sync-bch.json");
    let error = SyncResult::decode(Some(1), json).unwrap_err();
    assert!(matches!(
        error,
        Error::Command {
            command: "sync",
            ..
        }
    ));
    assert_eq!(error.reason(), Some(Reason::ServerDown));
    assert_eq!(error.network(), Some("bch"));
    assert_eq!(
        error.message(),
        Some(
            "The store at http://127.0.0.1:1/bch/ answered with an error hw could not read: HTTP 502. The server behind this address is down or too busy: try again later."
        )
    );
}

#[test]
fn cancellation_and_decline_remain_distinct_command_errors() {
    let examples = [
        (
            include_str!("fixtures/reasons/reason-cancelled.json"),
            Reason::Cancelled,
        ),
        (
            include_str!("fixtures/reasons/reason-declined.json"),
            Reason::Declined,
        ),
    ];
    for (json, reason) in examples {
        let error = SyncResult::decode(Some(1), json.as_bytes()).unwrap_err();
        assert!(matches!(
            error,
            Error::Command {
                command: "sync",
                ..
            }
        ));
        assert_eq!(error.reason(), Some(reason));
    }
}

#[test]
fn a_sync_result_must_agree_with_its_exit_status() {
    for (code, json) in [(0, OVERLAP), (1, SKIPPED)] {
        assert!(matches!(
            SyncResult::decode(Some(code), json),
            Err(Error::InvalidResponse { command: "sync" })
        ));
    }
}

#[test]
fn an_interruption_or_parser_refusal_has_no_sync_result() {
    for (code, json) in [
        (None, SUCCESS),
        (Some(1), b"".as_slice()),
        (Some(2), SUCCESS),
    ] {
        let error = SyncResult::decode(code, json).unwrap_err();
        assert!(
            matches!(error, Error::Exit { command: "sync", code: reported } if reported == code)
        );
        assert_eq!(error.reason(), None);
    }
}

#[test]
fn a_partial_sync_result_must_contain_all_of_its_required_fields() {
    for json in [
        br#"{"type":"sync","notsynced":[]}"#.as_slice(),
        br#"{"type":"sync","contactsheld":[],"notserved":[],"notsynced":[{"error":"Server is down"}],"syncres":[]}"#,
        br#"{"type":"portfolios","portfolios":[]}"#,
        br#"{"type":"sync","contactsheld":[{"contacts":false}],"notserved":[],"notsynced":[],"syncres":[]}"#,
        br#"{"type":"sync","contactsheld":[],"notserved":[],"notsynced":[],"syncres":[{"wallet":0,"portfolio":0,"network":"btc"}]}"#,
    ] {
        assert!(matches!(
            SyncResult::decode(Some(1), json),
            Err(Error::InvalidResponse { command: "sync" })
        ));
    }
}

#[test]
fn a_skipped_network_cannot_also_be_synced() {
    let mut json: Value = serde_json::from_slice(SKIPPED).unwrap();
    json["notserved"] = json!(["btc"]);
    assert!(matches!(
        SyncResult::decode(Some(0), &serde_json::to_vec(&json).unwrap()),
        Err(Error::InvalidResponse { command: "sync" })
    ));
}
