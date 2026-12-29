use hw_client::{BlockRef, CoinHold, Error, Transaction};
use serde_json::{Value, json};

use super::support::{HISTORY, PENDING, ledger, ledger_rows};

const OWN_ADDRESS: &str = "17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn";
const CONTACT_ADDRESS: &str = "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU";

#[test]
fn a_confirmed_payment_keeps_its_position_and_fractional_fee_rate() {
    let rows = ledger_rows();
    let payment = &rows[1];
    assert_eq!(
        payment.block,
        Some(BlockRef::Confirmed {
            height: 800001,
            position: 3,
        })
    );
    // 1000 sat / 275 vB, truncated to one decimal place, is 3.6 sat/vB.
    assert_eq!(payment.fee_rate, Some(3.6));
    assert_eq!(payment.lock_time, Some(0));
    assert_eq!(payment.version, Some(2));
    assert_eq!(payment.sequences, [4294967293, 4294967295, 4294967295]);
}

#[test]
fn outputs_keep_each_address_total_and_the_order_of_its_individual_amounts() {
    let rows = ledger_rows();
    let payment = &rows[1];
    let own_total = &payment.own_outputs[OWN_ADDRESS].value;
    let contact_total = &payment.other_outputs[CONTACT_ADDRESS];
    let reserve = "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo";
    assert_eq!((*own_total, *contact_total), (9000, 40000));
    assert_eq!(payment.output_amounts(OWN_ADDRESS, own_total), [2000, 7000]);
    assert_eq!(
        payment.output_amounts(CONTACT_ADDRESS, contact_total),
        [25000, 15000]
    );
    assert_eq!(
        payment.output_amounts(reserve, &payment.other_outputs[reserve]),
        [8000]
    );
}

#[test]
fn change_a_recipient_and_an_unclassified_output_remain_distinct() {
    let mut pending: Value = serde_json::from_str(PENDING).unwrap();
    pending["txs"][0]["tx"]["myoutputs"][OWN_ADDRESS]["change"] = json!(true);
    let mut history: Value = serde_json::from_str(HISTORY).unwrap();
    history["groups"][0]["txs"][0]["myoutputs"][OWN_ADDRESS]["change"] = json!(false);
    let rows = ledger(&history.to_string(), &pending.to_string())
        .client()
        .transactions(super::support::scope(1, 2), "btc")
        .unwrap();
    assert_eq!(rows[0].own_outputs[OWN_ADDRESS].change, Some(true));
    assert_eq!(rows[1].own_outputs[OWN_ADDRESS].change, Some(false));
    assert_eq!(rows[2].own_outputs[OWN_ADDRESS].change, None);
}

#[test]
fn a_change_flag_must_be_boolean_when_present() {
    let mut pending: Value = serde_json::from_str(PENDING).unwrap();
    pending["txs"][0]["tx"]["myoutputs"][OWN_ADDRESS]["change"] = Value::Null;
    let error = ledger(HISTORY, &pending.to_string())
        .client()
        .transactions(super::support::scope(1, 2), "btc")
        .unwrap_err();
    assert!(matches!(
        error,
        Error::InvalidResponse {
            command: "pendingtxs"
        }
    ));
}

#[test]
fn an_address_paid_twice_cannot_be_marked_as_change() {
    let mut history: Value = serde_json::from_str(HISTORY).unwrap();
    history["groups"][0]["txs"][0]["myoutputs"][OWN_ADDRESS]["change"] = json!(true);
    let error = ledger(&history.to_string(), PENDING)
        .client()
        .transactions(super::support::scope(1, 2), "btc")
        .unwrap_err();
    assert!(matches!(error, Error::InvalidResponse { command: "txs" }));
}

#[test]
fn a_contradictory_change_flag_fails_the_pending_read() {
    let mut pending: Value = serde_json::from_str(PENDING).unwrap();
    pending["txs"][0]["tx"]["myoutputs"][OWN_ADDRESS]["change"] = json!(true);

    let mut receipt = pending.clone();
    receipt["txs"][0]["tx"]["type"] = json!("incoming");

    let mut transfer = pending.clone();
    transfer["txs"][0]["tx"]["type"] = json!("internal");
    transfer["txs"][0]["tx"]["otheroutputs"] = json!({});

    pending["txs"][0]["tx"]["myoutputs"]["1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"] = json!({
        "type": "bip44", "path": "/0/0", "value": 5000, "change": true, "label": ""
    });
    for (case, reply) in [
        ("an incoming payment", receipt),
        ("a single destination", transfer),
        ("two change addresses", pending),
    ] {
        let error = ledger(HISTORY, &reply.to_string())
            .client()
            .transactions(super::support::scope(1, 2), "btc")
            .unwrap_err();
        assert!(
            matches!(
                error,
                Error::InvalidResponse {
                    command: "pendingtxs"
                }
            ),
            "{case}: {error}"
        );
    }
}

#[test]
fn addresses_keep_their_ownership_and_annotations() {
    let rows = ledger_rows();
    let payment = &rows[1];
    assert_eq!(payment.account_types, ["bip44"]);
    let input = &payment.own_inputs["1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"];
    assert_eq!(input.value, 50000);
    assert_eq!(input.label, "Workshop funds");
    assert_eq!(input.account_type, "bip44");
    assert_eq!(input.path, "/0/0");
    assert_eq!(
        payment.other_inputs["1BoatSLRHtKNngkdXEeobR76b53LETtpyT"],
        6000
    );
    let output = &payment.own_outputs[OWN_ADDRESS];
    assert_eq!(output.label, "Operations");
    assert_eq!(output.account_type, "bip44");
    assert_eq!(output.path, "/1/0");
    let contact = &payment.contacts[CONTACT_ADDRESS];
    assert_eq!(contact.address, "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU");
    assert_eq!(contact.label, "Repair Workshop");
    assert_eq!(contact.created, "2023-10-10T09:00:00Z");
    assert_eq!(contact.tags[0].name, "vendor");
    assert_eq!(contact.tags[0].color.as_deref(), Some("cyan"));
    let reserve = &payment.other_portfolios["17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo"];
    assert_eq!((reserve.wallet, reserve.portfolio), (1, 3));
    assert_eq!(reserve.path, "/0/0");
    assert_eq!(reserve.label, "Reserve");
    assert_eq!(payment.address_tags[OWN_ADDRESS][0].name, "reserve");
    assert_eq!(
        payment.address_tags[OWN_ADDRESS][0].color.as_deref(),
        Some("blue")
    );
    assert_eq!(payment.kept_address_tags, ["reserve"]);
    assert_eq!(payment.tags[0].name, "repairs");
    assert_eq!(payment.tags[0].color, None);
}

#[test]
fn an_own_input_keeps_the_spent_coin_and_its_funding_label() {
    let rows = ledger_rows();
    let payment = &rows[1];
    let input = &payment.own_inputs["1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj"];
    let [coin] = input.outpoints.as_slice() else {
        panic!("Expected one coin");
    };
    assert_eq!(
        coin.txid,
        "a16ab47fec4dadea83515835516e9240df6507475dd0f0c8cd4eba835cfd080e"
    );
    assert_eq!(coin.index, 0);
    assert_eq!(payment.input_labels[&coin.txid], "Funding");
}

#[test]
fn nonstandard_entries_keep_their_reported_values_and_scripts() {
    let rows = ledger_rows();
    let payment = &rows[1];
    let [input] = payment.nonstandard_inputs.as_slice() else {
        panic!("Expected one nonstandard input");
    };
    assert_eq!(
        (input.coinbase, input.value, input.address.as_deref()),
        (false, Some(2000), None)
    );
    assert_eq!(input.output, 1);
    assert_eq!(input.previous_script.as_deref(), Some("51"));
    assert_eq!(input.script, "");
    let [data, anyone_can_spend] = payment.nonstandard_outputs.as_slice() else {
        panic!("Expected two nonstandard outputs");
    };
    assert_eq!(
        (data.address.as_deref(), data.value, data.script.as_str()),
        (None, 0, "6a")
    );
    assert!(!data.spent);
    assert_eq!(data.spender, None);
    assert_eq!(anyone_can_spend.script, "51");
    assert!(anyone_can_spend.spent);
    let spender = anyone_can_spend.spender.as_ref().unwrap();
    assert_eq!(
        spender.txid,
        "0000000000000000000000000000000000000000000000000000000000000003"
    );
    assert_eq!(spender.input, 1);
}

#[test]
fn a_coinbase_input_has_no_previous_output_amount() {
    let rows = ledger_rows();
    let [input] = rows[3].nonstandard_inputs.as_slice() else {
        panic!("Expected one coinbase input");
    };
    assert!(input.coinbase);
    assert_eq!(
        (input.value, input.previous_script.as_deref()),
        (None, None)
    );
    assert_eq!(input.script, "0300350c");
}

#[test]
fn a_pending_replacement_can_be_unsigned_and_conflicted() {
    let rows = ledger_rows();
    let draft = &rows[0];
    let pending = draft.pending.as_ref().unwrap();
    assert_eq!((draft.txid.as_deref(), draft.balance), (None, None));
    assert_eq!(draft.block, Some(BlockRef::Mempool { mempool: 0 }));
    assert_eq!(draft.lock_time, Some(800002));
    assert_eq!(draft.change_in_fee, Some(28));
    assert_eq!(
        pending.nosighash,
        "0000000000000000000000000000000000000000000000000000000000000007"
    );
    assert_eq!(pending.created.as_deref(), Some("2023-11-14T22:14:00Z"));
    assert_eq!(
        (pending.signed, pending.online, pending.conflicted),
        (false, false, true)
    );
    assert_eq!(
        pending.replaces,
        ["0000000000000000000000000000000000000000000000000000000000000002"]
    );
}

#[test]
fn a_replaced_payment_keeps_its_replacement_id_without_a_running_balance() {
    let rows = ledger_rows();
    let replaced = &rows[2];
    assert!(replaced.dead);
    assert_eq!(replaced.balance, None);
    assert_eq!(
        replaced.block,
        Some(BlockRef::Mempool {
            mempool: 1699999900
        })
    );
    assert_eq!(
        replaced.replaced_by,
        ["a94ab55b668b0e2b42edd7d2dcead11137f4b8431d6816245da1b004f83836b1"]
    );
}

#[test]
fn a_file_view_keeps_the_address_gap_and_rival_warnings() {
    let reply: Value = serde_json::from_str(include_str!("../fixtures/show-file.json")).unwrap();
    let tx: Transaction = serde_json::from_value(reply["tx"].clone()).unwrap();
    assert_eq!(tx.pending.unwrap().created, None);
    let [used, unused] = tx.past_gap.as_slice() else {
        panic!("Expected two address-gap warnings");
    };
    assert_eq!(
        (used.path.as_str(), used.after.as_deref(), used.gap),
        ("/1/30", Some("/1/2"), 20)
    );
    assert_eq!(
        (unused.path.as_str(), unused.after.as_deref(), unused.gap),
        ("/0/25", None, 20)
    );
    assert_eq!(unused.account_type, "bip84");
    let [same, other] = tx.rivals.as_slice() else {
        panic!("Expected two rival warnings");
    };
    assert!(same.in_wallet);
    assert_eq!(same.portfolio, None);
    assert_eq!(same.hold, CoinHold::Spends);
    assert!(!same.sent);
    let portfolio = other.portfolio.unwrap();
    assert_eq!((portfolio.wallet, portfolio.portfolio), (1, 3));
    assert_eq!(
        other.pending,
        "b2d4f6a8c0ffee00000000000000000000000000000000000000000000000001"
    );
    assert_eq!(other.coin.index, 1);
    assert_eq!(other.hold, CoinHold::Replaces);
    assert!(other.sent);
}

#[test]
fn malformed_output_breakdowns_fail_the_history_read() {
    let mut history: Value = serde_json::from_str(HISTORY).unwrap();
    for (case, breakdown) in [
        ("an empty list", json!({ (OWN_ADDRESS): [] })),
        ("only one amount", json!({ (OWN_ADDRESS): [9000] })),
        ("a missing address total", json!({ "missing": [1, 2] })),
        ("an empty address", json!({ "": [1, 2] })),
        (
            "an inconsistent total",
            json!({ (OWN_ADDRESS): [2000, 6000] }),
        ),
        (
            "an overflowing sum",
            json!({ (OWN_ADDRESS): [18446744073709551615_u64, 9001] }),
        ),
    ] {
        history["groups"][0]["txs"][0]["repeatedoutputs"] = breakdown;
        let error = ledger(&history.to_string(), PENDING)
            .client()
            .transactions(super::support::scope(1, 2), "btc")
            .unwrap_err();
        assert!(
            matches!(error, Error::InvalidResponse { command: "txs" }),
            "{case}: {error}"
        );
    }
}

#[test]
fn inconsistent_output_totals_fail_the_pending_read() {
    let mut pending: Value = serde_json::from_str(PENDING).unwrap();
    pending["txs"][0]["tx"]["repeatedoutputs"] = json!({ (OWN_ADDRESS): [1, 2] });
    let error = ledger(HISTORY, &pending.to_string())
        .client()
        .transactions(super::support::scope(1, 2), "btc")
        .unwrap_err();
    assert!(matches!(
        error,
        Error::InvalidResponse {
            command: "pendingtxs"
        }
    ));
}
