use hw_client::Error;
use serde_json::{Value, json};

use super::support::{CHANGE, FakeHw, RECEIVING, address_rows, addresses, unsynced_addresses};

#[test]
fn receiving_addresses_keep_wallet_order_even_when_two_accounts_share_a_path() {
    let rows = address_rows(false);
    let [reserve, workshop, unused, spent] = rows.as_slice() else {
        panic!("Expected two receiving addresses per account");
    };
    assert_eq!(
        (&*reserve.account_type, &*reserve.derivation),
        ("bip44", "/0/1")
    );
    assert_eq!(reserve.tags[0].name, "reserve");
    assert_eq!(workshop.label, "Workshop funds");
    assert_eq!(
        (&*unused.account_type, &*unused.derivation),
        ("bip84", "/0/1")
    );
    assert_eq!(unused.balance.as_ref().unwrap().txs, 0);
    let balance = spent.balance.as_ref().unwrap();
    assert_eq!((balance.txs, balance.received, balance.total), (2, 8000, 0));
}

#[test]
fn address_paths_do_not_need_the_database_account_number() {
    let mut reply: Value = serde_json::from_str(RECEIVING).unwrap();
    for group in reply["groups"].as_array_mut().unwrap() {
        for address in group["addresses"].as_array_mut().unwrap() {
            address.as_object_mut().unwrap().remove("account");
        }
    }
    let fake = addresses(&reply.to_string(), CHANGE);
    let rows = fake.client().addresses(1, 2, "btc", false).unwrap();
    assert_eq!(
        (&*rows[2].account_type, &*rows[2].derivation),
        ("bip84", "/0/1")
    );
}

#[test]
fn change_is_read_separately_and_can_be_spendable_before_confirmation() {
    let rows = address_rows(true);
    let [change] = rows.as_slice() else {
        panic!("Expected one change address");
    };
    assert!(change.internal);
    assert_eq!(change.derivation, "/1/0");
    let balance = change.balance.as_ref().unwrap();
    assert_eq!((balance.spendable, balance.unconfirmed), (7000, 7000));
}

#[test]
fn an_address_before_the_first_sync_has_a_label_and_no_known_usage() {
    let rows = unsynced_addresses();
    assert_eq!(rows[0].label, "Invoice 17");
    assert_eq!(rows[0].balance, None);
}

#[test]
fn a_portfolio_without_change_can_have_no_group() {
    let fake = addresses(RECEIVING, r#"{"type":"addresses","groups":[]}"#);
    assert!(
        fake.client()
            .addresses(1, 2, "btc", true)
            .unwrap()
            .is_empty()
    );
}

#[test]
fn a_child_index_skipped_by_the_wallet_is_not_a_missing_address() {
    let mut reply: Value = serde_json::from_str(RECEIVING).unwrap();
    reply["groups"][0]["addresses"]
        .as_array_mut()
        .unwrap()
        .remove(1);
    let fake = addresses(&reply.to_string(), CHANGE);
    let rows = fake.client().addresses(1, 2, "btc", false).unwrap();
    assert_eq!(rows.len(), 3);
    assert_eq!(rows[0].derivation, "/0/1");
}

#[test]
fn every_account_must_belong_to_the_requested_wallet_portfolio_and_network() {
    for (field, value) in [
        ("network", json!("bch")),
        ("wallet", json!(5)),
        ("portfolio", json!(3)),
    ] {
        let mut reply: Value = serde_json::from_str(RECEIVING).unwrap();
        reply["groups"][1][field] = value;
        let fake = addresses(&reply.to_string(), CHANGE);
        assert!(matches!(
            fake.client().addresses(1, 2, "btc", false),
            Err(Error::InvalidResponse {
                command: "addresses"
            })
        ));
    }
}

#[test]
fn a_receiving_row_must_have_a_receiving_path_in_the_right_account() {
    for (field, value) in [
        ("type", json!("bip84")),
        ("internal", json!(true)),
        ("derivation", json!("/1/1")),
        ("index", json!(0)),
    ] {
        let mut reply: Value = serde_json::from_str(RECEIVING).unwrap();
        reply["groups"][0]["addresses"][0][field] = value;
        let fake = addresses(&reply.to_string(), CHANGE);
        assert!(matches!(
            fake.client().addresses(1, 2, "btc", false),
            Err(Error::InvalidResponse {
                command: "addresses"
            })
        ));
    }
}

#[test]
fn a_change_request_rejects_receiving_addresses() {
    let fake = addresses(RECEIVING, RECEIVING);
    assert!(matches!(
        fake.client().addresses(1, 2, "btc", true),
        Err(Error::InvalidResponse {
            command: "addresses"
        })
    ));
}

#[test]
fn two_paths_cannot_identify_the_same_address() {
    let mut reply: Value = serde_json::from_str(RECEIVING).unwrap();
    reply["groups"][0]["addresses"][1]["address"] = json!("1BoatSLRHtKNngkdXEeobR76b53LETtpyT");
    let fake = addresses(&reply.to_string(), CHANGE);
    assert!(matches!(
        fake.client().addresses(1, 2, "btc", false),
        Err(Error::InvalidResponse {
            command: "addresses"
        })
    ));
}

#[test]
fn changing_the_active_portfolio_invalidates_even_an_empty_address_list() {
    let fake = FakeHw::new(super::CHANGING_PORTFOLIO);
    assert!(matches!(
        fake.client().addresses(1, 2, "btc", false),
        Err(Error::ActivePortfolioChanged)
    ));
}

#[test]
fn bitcoin_cash_preserves_the_prefix_for_copying_and_qr_codes() {
    let mut reply: Value = serde_json::from_str(CHANGE).unwrap();
    reply["groups"][0]["network"] = json!("bch");
    reply["groups"][0]["addresses"][0]["address"] =
        json!("bitcoincash:qzvzk6v4gdxt705vcmt3nxwwl7j3pfzercknlz3k4u");
    let fake = FakeHw::serving(&[
        (super::ACTIVE_ARGS, super::ACTIVE, 0),
        (
            "addresses --network bch --change --json",
            &reply.to_string(),
            0,
        ),
    ]);
    let rows = fake.client().addresses(1, 2, "bch", true).unwrap();
    assert_eq!(
        rows[0].address,
        "bitcoincash:qzvzk6v4gdxt705vcmt3nxwwl7j3pfzercknlz3k4u"
    );
}

#[test]
fn an_address_cannot_include_a_payment_request() {
    let mut reply: Value = serde_json::from_str(RECEIVING).unwrap();
    reply["groups"][0]["addresses"][0]["address"] =
        json!("bitcoin:1BoatSLRHtKNngkdXEeobR76b53LETtpyT?amount=1");
    let fake = addresses(&reply.to_string(), CHANGE);
    assert!(matches!(
        fake.client().addresses(1, 2, "btc", false),
        Err(Error::InvalidResponse {
            command: "addresses"
        })
    ));
}
