use hw_client::Error;
use serde_json::{Value, json};

use super::{
    last_sync_support::{LEDGER, portfolios},
    receive_support::{FIRST, LATEST, RECEIVED, issuing, latest},
    support::{FakeHw, scope},
};

// Reading the latest address must preserve the newest receiving path without a write.
#[test]
fn the_latest_receiving_address_is_read_with_an_explicit_order_and_limit() {
    let fake = latest(LATEST);
    let address = fake
        .client()
        .latest_receiving(scope(0, 0), "btc", "bip84")
        .unwrap()
        .unwrap();
    assert_eq!(
        address.address,
        "bc1qqdensnp26rdechmq669tjk4s2wsyjr04nw3mc2"
    );
    assert_eq!(address.derivation, "/0/1");
    assert_eq!(address.index, 1);
    assert_eq!(address.account_type, "bip84");
    assert!(!address.internal);
    assert_eq!(address.balance, None);
}

// The first issued address stays available without asking hw to issue another.
#[test]
fn an_existing_first_address_is_a_normal_read() {
    let fake = latest(FIRST);
    let address = fake
        .client()
        .latest_receiving(scope(0, 0), "btc", "bip84")
        .unwrap()
        .unwrap();
    assert_eq!(
        address.address,
        "bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc"
    );
    assert_eq!(address.derivation, "/0/0");
    assert_eq!(address.label, "first");
}

// A portfolio without a receiving address must return None rather than issue one.
#[test]
fn no_existing_receiving_address_is_an_ordinary_empty_result() {
    let fake = latest(r#"{"type":"addresses","groups":[]}"#);
    assert_eq!(
        fake.client()
            .latest_receiving(scope(0, 0), "btc", "bip84")
            .unwrap(),
        None
    );
}

// One explicit issue request must call receive once and preserve the returned address.
#[test]
fn issuing_an_address_runs_exactly_one_scoped_receive_command() {
    let fake = issuing(RECEIVED, 0);
    let address = fake.client().receive(scope(0, 0), "btc", "bip84").unwrap();
    assert_eq!(
        address.address,
        "bc1qqdensnp26rdechmq669tjk4s2wsyjr04nw3mc2"
    );
    assert_eq!(address.derivation, "/0/1");
    assert_eq!(address.balance, None);
    assert_eq!(
        std::fs::read_to_string(fake.directory.join("hw fixture.calls")).unwrap(),
        "receive --in-wallet bc560f95 --in-portfolio 0 --network btc --type bip84 --json\n"
    );
}

// An issue refusal must be returned directly, without retrying or dropping scope.
#[test]
fn an_address_gap_refusal_does_not_retry_receive() {
    let fake = issuing(
        r#"{"type":"error","error":"The address gap was reached."}"#,
        1,
    );
    let error = fake
        .client()
        .receive(scope(0, 0), "btc", "bip84")
        .unwrap_err();
    assert_eq!(error.message(), Some("The address gap was reached."));
    assert_eq!(
        std::fs::read_to_string(fake.directory.join("hw fixture.calls")).unwrap(),
        "receive --in-wallet bc560f95 --in-portfolio 0 --network btc --type bip84 --json\n"
    );
}

// Latest-address replies must keep the requested portfolio, network, type and one-row limit.
#[test]
fn wrong_or_oversized_latest_address_groups_are_rejected() {
    for (field, value) in [
        ("wallet", json!(1)),
        ("portfolio", json!(1)),
        ("network", json!("bch")),
    ] {
        let mut reply: Value = serde_json::from_str(LATEST).unwrap();
        reply["groups"][0][field] = value;
        let fake = latest(&reply.to_string());
        assert!(matches!(
            fake.client().latest_receiving(scope(0, 0), "btc", "bip84"),
            Err(Error::InvalidResponse {
                command: "addresses"
            })
        ));
    }
    let mut reply: Value = serde_json::from_str(LATEST).unwrap();
    let second = reply["groups"][0]["addresses"][0].clone();
    reply["groups"][0]["addresses"]
        .as_array_mut()
        .unwrap()
        .push(second);
    let fake = latest(&reply.to_string());
    assert!(matches!(
        fake.client().latest_receiving(scope(0, 0), "btc", "bip84"),
        Err(Error::InvalidResponse {
            command: "addresses"
        })
    ));
}

// A valid row from another account type must not replace the chosen account's address.
#[test]
fn latest_address_groups_must_match_the_requested_account_type() {
    let mut reply: Value = serde_json::from_str(LATEST).unwrap();
    reply["groups"][0]["accounts"][0]["type"] = json!("bip44");
    reply["groups"][0]["addresses"][0]["type"] = json!("bip44");
    let fake = latest(&reply.to_string());
    assert!(matches!(
        fake.client().latest_receiving(scope(0, 0), "btc", "bip84"),
        Err(Error::InvalidResponse {
            command: "addresses"
        })
    ));
}

// An issuing reply must identify the requested account before its address is shown.
#[test]
fn cross_scope_or_wrong_account_issue_replies_are_rejected() {
    for (field, value) in [
        ("wallet", json!(1)),
        ("portfolio", json!(1)),
        ("network", json!("bch")),
        ("type", json!("bip44")),
    ] {
        let mut reply: Value = serde_json::from_str(RECEIVED).unwrap();
        reply["account"][field] = value;
        let fake = issuing(&reply.to_string(), 0);
        assert!(matches!(
            fake.client().receive(scope(0, 0), "btc", "bip84"),
            Err(Error::InvalidResponse { command: "receive" })
        ));
    }
}

// A receiving address must have a receiving path, matching type and a valid balance.
#[test]
fn malformed_issued_addresses_are_rejected() {
    for (field, value) in [
        ("internal", json!(true)),
        ("derivation", json!("/1/1")),
        ("index", json!(2)),
        ("type", json!("bip44")),
        ("address", json!("bitcoin:address?amount=1")),
    ] {
        let mut reply: Value = serde_json::from_str(RECEIVED).unwrap();
        reply["address"][field] = value;
        let fake = issuing(&reply.to_string(), 0);
        assert!(matches!(
            fake.client().receive(scope(0, 0), "btc", "bip84"),
            Err(Error::InvalidResponse { command: "receive" })
        ));
    }
    let mut reply: Value = serde_json::from_str(RECEIVED).unwrap();
    reply["address"]["balance"]["spendable"] = json!(1);
    let fake = issuing(&reply.to_string(), 0);
    assert!(matches!(
        fake.client().receive(scope(0, 0), "btc", "bip84"),
        Err(Error::InvalidResponse { command: "receive" })
    ));
}

// Unsupported account types must fail before a wallet process can run.
#[test]
fn invalid_account_choices_are_rejected_before_reading_or_issuing() {
    for (network, kind) in [
        ("btc", ""),
        ("btc", "--help"),
        ("btc", "other"),
        ("bch", "bip84"),
        ("bchtest4", "bip84"),
    ] {
        let fake = FakeHw::new("exit 99");
        assert!(matches!(
            fake.client().latest_receiving(scope(0, 0), network, kind),
            Err(Error::InvalidAccountType)
        ));
        assert!(matches!(
            fake.client().receive(scope(0, 0), network, kind),
            Err(Error::InvalidAccountType)
        ));
    }
}

// Default settings are read without a portfolio or an address write.
#[test]
fn receiving_defaults_are_read_as_network_and_type() {
    let fake = FakeHw::serving(&[(
        "showconfig --network --type --json",
        r#"{"type":"showconfig","settings":[{"key":"default-network","value":"btc"},{"key":"default-type","value":"bip84"}]}"#,
        0,
    )]);
    assert_eq!(
        fake.client().receiving_defaults().unwrap(),
        ("btc".into(), "bip84".into())
    );
}

// Missing, duplicate or invalid defaults must not silently select another account.
#[test]
fn malformed_receiving_defaults_are_rejected() {
    for settings in [
        json!([]),
        json!([{"key":"default-network","value":"btc"},{"key":"default-type","value":"other"}]),
        json!([{"key":"default-network","value":"btc"},{"key":"default-type","value":"bip84"},{"key":"default-type","value":"bip44"}]),
        json!([{"key":"default-network","value":1},{"key":"default-type","value":"bip84"}]),
    ] {
        let reply = json!({"type":"showconfig","settings":settings}).to_string();
        let fake = FakeHw::serving(&[("showconfig --network --type --json", &reply, 0)]);
        assert!(matches!(
            fake.client().receiving_defaults(),
            Err(Error::InvalidResponse {
                command: "showconfig"
            })
        ));
    }
}

// Available account types are retained without any account key material.
#[test]
fn portfolio_networks_expose_only_their_available_account_types() {
    let fake = portfolios(LEDGER);
    let overview = fake.client().overview().unwrap();
    let networks = &overview.portfolios[0].networks;
    assert_eq!(networks[0].accounts, ["bip44", "bip84"]);
    assert_eq!(networks[1].accounts, ["bip44"]);
    assert!(!format!("{networks:?}").contains("xpub"));
}

// Duplicate, unknown and incomplete account rows must not become account choices.
#[test]
fn malformed_available_account_types_are_rejected() {
    for accounts in [
        json!([{"type":"bip84"},{"type":"bip84"}]),
        json!([{"type":"other"}]),
        json!([{"xpubkey":"unused synthetic key field"}]),
    ] {
        let mut reply: Value = serde_json::from_str(LEDGER).unwrap();
        reply["portfolios"][0]["networks"][0]["accounts"] = accounts;
        super::last_sync_support::assert_invalid(&reply);
    }
}
