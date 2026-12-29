use hw_client::{Error, PortfolioScope, Reason};
use serde_json::{Value, json};

use super::{
    last_sync_support::{LEDGER, assert_invalid, portfolios},
    support::{FakeHw, RECEIVING, scope},
};

// A portfolio's fingerprint, not the reusable wallet index, identifies the selected wallet.
#[test]
fn a_portfolio_supplies_its_fingerprint_and_numeric_response_identity() {
    let fake = portfolios(LEDGER);
    let overview = fake.client().overview().unwrap();
    let portfolio = &overview.portfolios[0];
    assert_eq!(portfolio.fingerprint, 0xbc560f95);
    assert_eq!(
        PortfolioScope::from(portfolio),
        PortfolioScope {
            fingerprint: 0xbc560f95,
            wallet: 0,
            portfolio: 0
        }
    );
}

// Uppercase hexadecimal fingerprints identify the same wallet.
#[test]
fn uppercase_wallet_fingerprints_decode_without_changing_the_identity() {
    let mut reply: Value = serde_json::from_str(LEDGER).unwrap();
    reply["portfolios"][0]["fingerprint"] = json!("BC560F95");
    let fake = portfolios(&reply.to_string());
    assert_eq!(
        fake.client().overview().unwrap().portfolios[0].fingerprint,
        0xbc560f95
    );
}

// A fingerprint must be present and consist of exactly eight hexadecimal digits.
#[test]
fn missing_or_malformed_fingerprints_are_rejected() {
    for fingerprint in [
        json!(null),
        json!(123),
        json!(""),
        json!("bc560f9"),
        json!("0xbc560f95"),
        json!("bc560f9g"),
    ] {
        let mut reply: Value = serde_json::from_str(LEDGER).unwrap();
        reply["portfolios"][0]["fingerprint"] = fingerprint;
        assert_invalid(&reply);
    }
    let mut reply: Value = serde_json::from_str(LEDGER).unwrap();
    reply["portfolios"][0]
        .as_object_mut()
        .unwrap()
        .remove("fingerprint");
    assert_invalid(&reply);
}

// Ambiguous portfolio identities and multiple terminal selections must not reach the UI.
#[test]
fn ambiguous_portfolio_choices_are_rejected() {
    for (wallet, portfolio, fingerprint, active) in [
        (0, 0, "bc560f95", false),
        (0, 1, "deadbeef", false),
        (1, 0, "bc560f95", false),
        (0, 1, "bc560f95", true),
    ] {
        let mut reply: Value = serde_json::from_str(LEDGER).unwrap();
        let mut second = reply["portfolios"][0].clone();
        second["wallet"] = json!(wallet);
        second["portfolio"] = json!(portfolio);
        second["fingerprint"] = json!(fingerprint);
        second["active"] = json!(active);
        reply["portfolios"].as_array_mut().unwrap().push(second);
        assert_invalid(&reply);
    }
}

// Terminal selection is retained as metadata and does not select the app's portfolio.
#[test]
fn a_listing_without_a_terminal_active_marker_keeps_its_portfolio() {
    let mut reply: Value = serde_json::from_str(LEDGER).unwrap();
    reply["portfolios"][0]["active"] = json!(false);
    let fake = portfolios(&reply.to_string());
    let overview = fake.client().overview().unwrap();
    assert_eq!(overview.portfolios.len(), 1);
    assert!(!overview.portfolios[0].active);
    assert_eq!(overview.portfolios[0].fingerprint, 0xbc560f95);
}

// Scope flags are mandatory and preserve leading zeros without consulting active state.
#[test]
fn scoped_reads_use_eight_hex_digits_and_the_selected_portfolio_index() {
    let fake = FakeHw::serving(&[(
        "addresses --in-wallet 00001234 --in-portfolio 2 --network btc --json",
        RECEIVING,
        0,
    )]);
    let requested = PortfolioScope {
        fingerprint: 0x1234,
        wallet: 1,
        portfolio: 2,
    };
    assert_eq!(
        fake.client()
            .addresses(requested, "btc", false)
            .unwrap()
            .len(),
        4
    );
}

// Every pending row must belong to the requested wallet, portfolio and network.
#[test]
fn scoped_pending_rows_from_another_numeric_scope_are_refused() {
    for (field, value) in [
        ("wallet", json!(5)),
        ("portfolio", json!(5)),
        ("network", json!("bch")),
    ] {
        let mut pending: Value = serde_json::from_str(super::support::PENDING).unwrap();
        pending["txs"][0][field] = value;
        pending["txs"][0]["tx"]["network"] = pending["txs"][0]["network"].clone();
        let fake = super::support::ledger(super::support::HISTORY, &pending.to_string());
        assert!(matches!(
            fake.client().transactions(scope(1, 2), "btc"),
            Err(Error::InvalidResponse {
                command: "pendingtxs"
            })
        ));
    }
}

// Scoped refusals are surfaced as typed reasons and never retried without scope.
#[test]
fn unknown_and_wrong_portfolios_keep_the_backend_reason() {
    for (reason, reply) in [
        (
            Reason::UnknownPortfolio,
            include_str!("../fixtures/reasons/reason-unknownportfolio.json"),
        ),
        (
            Reason::NotInPortfolio,
            include_str!("../fixtures/reasons/reason-notinportfolio.json"),
        ),
    ] {
        let fake = FakeHw::serving(&[(
            "addresses --in-wallet bc560f95 --in-portfolio 2 --network btc --json",
            reply,
            1,
        )]);
        let error = fake
            .client()
            .addresses(scope(1, 2), "btc", false)
            .unwrap_err();
        assert_eq!(error.reason(), Some(reason));
        assert!(matches!(
            error,
            Error::Command {
                command: "addresses",
                ..
            }
        ));
    }
}
