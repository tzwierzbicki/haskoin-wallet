use hw_client::Error;
use serde_json::{Value, json};

use super::EMPTY_SCOPED_LISTS;
use super::support::{FakeHw, HISTORY, PENDING};

#[test]
fn each_network_has_its_own_history_limit_and_running_balances() {
    let bch = HISTORY.replace("\"btc\"", "\"bch\"");
    let fake = FakeHw::serving(&[
        (
            "txs --in-wallet bc560f95 --in-portfolio 2 --network btc --max 3 --json",
            HISTORY,
            0,
        ),
        (
            "txs --in-wallet bc560f95 --in-portfolio 2 --network bch --max 3 --json",
            &bch,
            0,
        ),
        (
            "pendingtxs --in-wallet bc560f95 --in-portfolio 2 --json",
            PENDING,
            0,
        ),
    ]);
    let rows = fake
        .client()
        .activity(super::support::scope(1, 2), &["btc", "bch"], 3)
        .unwrap();
    let posted: Vec<_> = rows
        .iter()
        .filter(|(_, row)| row.pending.is_none())
        .map(|(network, row)| (network.as_str(), row.balance))
        .collect();
    // On each network, the original 50,000 sat less 41,000 sat leaves 9,000 sat.
    // The replaced payment has no running balance.
    assert_eq!(
        posted,
        [
            ("btc", Some(9000)),
            ("btc", None),
            ("btc", Some(50000)),
            ("bch", Some(9000)),
            ("bch", None),
            ("bch", Some(50000)),
        ]
    );
}

#[test]
fn cross_scope_pending_activity_is_rejected_instead_of_filtered() {
    let mut pending: Value = serde_json::from_str(PENDING).unwrap();
    let rows = pending["txs"].as_array_mut().unwrap();
    for (field, value) in [
        ("wallet", json!(5)),
        ("portfolio", json!(5)),
        ("network", json!("bch")),
    ] {
        let mut other = rows[0].clone();
        other[field] = value;
        other["tx"]["network"] = other["network"].clone();
        rows.push(other);
    }
    let fake = FakeHw::serving(&[
        (
            "txs --in-wallet bc560f95 --in-portfolio 2 --network btc --max 1 --json",
            r#"{"type":"txs","groups":[]}"#,
            0,
        ),
        (
            "pendingtxs --in-wallet bc560f95 --in-portfolio 2 --json",
            &pending.to_string(),
            0,
        ),
    ]);
    assert!(matches!(
        fake.client()
            .activity(super::support::scope(1, 2), &["btc"], 1),
        Err(Error::InvalidResponse {
            command: "pendingtxs"
        })
    ));
}

#[test]
fn activity_keeps_its_scope_when_the_terminal_selection_changes() {
    let fake = FakeHw::new(EMPTY_SCOPED_LISTS);
    assert!(
        fake.client()
            .activity(super::support::scope(1, 2), &["btc"], 3)
            .unwrap()
            .is_empty()
    );
}

#[test]
fn an_overview_without_synced_networks_needs_no_activity_commands() {
    let fake = FakeHw::new("exit 91");
    assert!(
        fake.client()
            .activity(super::support::scope(1, 2), &[], 3)
            .unwrap()
            .is_empty()
    );
}

#[test]
fn activity_rejects_a_history_longer_than_the_requested_page() {
    let fake = FakeHw::serving(&[
        (
            "txs --in-wallet bc560f95 --in-portfolio 2 --network btc --max 1 --json",
            HISTORY,
            0,
        ),
        (
            "pendingtxs --in-wallet bc560f95 --in-portfolio 2 --json",
            PENDING,
            0,
        ),
    ]);
    assert!(matches!(
        fake.client()
            .activity(super::support::scope(1, 2), &["btc"], 1),
        Err(Error::InvalidResponse { command: "txs" })
    ));
}

#[test]
fn the_ledger_rejects_a_payment_disappearing_between_listings() {
    let fake = super::support::pending_removed_during_read();
    assert!(matches!(
        fake.client()
            .transactions(super::support::scope(1, 2), "btc"),
        Err(Error::PendingChanged)
    ));
}

#[test]
fn the_overview_rejects_a_payment_disappearing_between_listings() {
    let fake = super::support::pending_removed_during_read();
    assert!(matches!(
        fake.client()
            .activity(super::support::scope(1, 2), &["btc"], 6),
        Err(Error::PendingChanged)
    ));
}
