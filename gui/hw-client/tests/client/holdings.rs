use hw_client::{CoinBalance, CoinLock, Error};
use serde_json::{Value, json};

use super::support::{BALANCES, COINS, FakeHw, balances, coin_rows, holdings};

#[test]
fn the_unspendable_balance_separates_pending_payments_from_tag_locks() {
    // 50,000 held + 2,000 tagged + 7,000 spendable = 59,000 sat.
    assert_eq!(
        balances()["btc"],
        CoinBalance {
            total: 59000,
            spendable: 7000,
            unspendable: 52000,
            locked_by_tx: 50000,
            locked_by_user: 0,
            locked_by_tag: 2000,
            locked_by_tokens: 0,
            not_spendable_yet: 0,
        }
    );
}

#[test]
fn a_never_synced_placeholder_is_not_a_known_balance() {
    assert!(!balances().contains_key("bch"));
}

#[test]
fn an_unbalanced_or_overflowing_breakdown_is_rejected() {
    let mut reply: Value = serde_json::from_str(BALANCES).unwrap();
    // The pending amount is 50,000. Neither value adds to 52,000 with the 2,000 tag lock.
    for amount in [49999, 18446744073709551615_u64] {
        reply["groups"][0]["total"]["lockedbytx"] = json!(amount);
        let fake = holdings(&reply.to_string(), COINS);
        assert!(matches!(
            fake.client().balances(super::support::scope(1, 2)),
            Err(Error::InvalidResponse {
                command: "balances"
            })
        ));
    }
}

#[test]
fn a_balance_group_from_another_wallet_is_rejected() {
    let mut reply: Value = serde_json::from_str(BALANCES).unwrap();
    reply["groups"][0]["wallet"] = json!(3);
    let fake = holdings(&reply.to_string(), COINS);
    assert!(matches!(
        fake.client().balances(super::support::scope(1, 2)),
        Err(Error::InvalidResponse {
            command: "balances"
        })
    ));
}

#[test]
fn coins_remain_in_wallet_order_with_their_own_spending_status() {
    let rows = coin_rows();
    let [change, reserve, held] = rows.as_slice() else {
        panic!("Expected change, a tagged coin and a held coin");
    };
    assert_eq!(
        (
            change.value,
            change.change,
            change.confirmations,
            change.spendable
        ),
        (7000, true, 0, true)
    );
    assert_eq!((reserve.value, reserve.lock), (2000, Some(CoinLock::Tag)));
    assert_eq!(reserve.address_tags[0].name, "reserve");
    assert_eq!(
        (held.value, held.lock),
        (50000, Some(CoinLock::Transaction))
    );
    assert_eq!(
        held.locked_by.as_deref(),
        Some("0000000000000000000000000000000000000000000000000000000000000007")
    );
}

#[test]
fn a_pending_replacement_can_hold_a_coin_without_spending_it() {
    let mut reply: Value = serde_json::from_str(COINS).unwrap();
    reply["groups"][0]["coins"][2]["lock"] = json!("replacement");
    let fake = holdings(BALANCES, &reply.to_string());
    let rows = fake
        .client()
        .coins(super::support::scope(1, 2), "btc")
        .unwrap();
    assert_eq!(rows[2].lock, Some(CoinLock::Replacement));
    assert_eq!(
        rows[2].locked_by.as_deref(),
        Some("0000000000000000000000000000000000000000000000000000000000000007")
    );
}

#[test]
fn a_held_coin_requires_the_payment_that_holds_it() {
    let mut reply: Value = serde_json::from_str(COINS).unwrap();
    reply["groups"][0]["coins"][2]["lockedby"] = Value::Null;
    let fake = holdings(BALANCES, &reply.to_string());
    assert!(matches!(
        fake.client().coins(super::support::scope(1, 2), "btc"),
        Err(Error::InvalidResponse { command: "coins" })
    ));
}

#[test]
fn a_locked_coin_cannot_be_listed_as_spendable() {
    let mut reply: Value = serde_json::from_str(COINS).unwrap();
    reply["groups"][0]["coins"][1]["spendable"] = json!(true);
    let fake = holdings(BALANCES, &reply.to_string());
    assert!(matches!(
        fake.client().coins(super::support::scope(1, 2), "btc"),
        Err(Error::InvalidResponse { command: "coins" })
    ));
}

#[test]
fn one_output_cannot_appear_twice_in_the_coin_list() {
    let mut reply: Value = serde_json::from_str(COINS).unwrap();
    reply["groups"][0]["coins"][1]["outpoint"] = reply["groups"][0]["coins"][0]["outpoint"].clone();
    let fake = holdings(BALANCES, &reply.to_string());
    assert!(matches!(
        fake.client().coins(super::support::scope(1, 2), "btc"),
        Err(Error::InvalidResponse { command: "coins" })
    ));
}

#[test]
fn an_empty_coin_group_must_match_the_synced_network_and_portfolio() {
    let mut reply: Value = serde_json::from_str(COINS).unwrap();
    reply["groups"][0]["coins"] = json!([]);
    for (field, value) in [
        ("network", json!("bch")),
        ("portfolio", json!(5)),
        ("synced", json!(false)),
    ] {
        let mut wrong = reply.clone();
        wrong["groups"][0][field] = value;
        let fake = holdings(BALANCES, &wrong.to_string());
        assert!(matches!(
            fake.client().coins(super::support::scope(1, 2), "btc"),
            Err(Error::InvalidResponse { command: "coins" })
        ));
    }
}

#[test]
fn a_synced_network_without_coins_can_have_no_group() {
    let fake = holdings(BALANCES, r#"{"type":"coins","groups":[]}"#);
    assert!(
        fake.client()
            .coins(super::support::scope(1, 2), "btc")
            .unwrap()
            .is_empty()
    );
}

#[test]
fn a_coin_read_does_not_depend_on_the_terminal_selection() {
    let fake = FakeHw::new(super::EMPTY_SCOPED_LISTS);
    assert!(
        fake.client()
            .coins(super::support::scope(1, 2), "btc")
            .unwrap()
            .is_empty()
    );
}

#[test]
fn a_balance_read_does_not_depend_on_the_terminal_selection() {
    let fake = FakeHw::new(super::EMPTY_SCOPED_LISTS);
    assert!(
        fake.client()
            .balances(super::support::scope(1, 2))
            .unwrap()
            .is_empty()
    );
}
