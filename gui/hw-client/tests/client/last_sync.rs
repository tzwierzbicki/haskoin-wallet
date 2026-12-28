use hw_client::LastSync;
use serde_json::{Value, json};

use super::last_sync_support::{LEDGER, PARTIAL, ZERO, assert_invalid, portfolios};

#[test]
fn captured_synced_networks_preserve_the_sync_time_and_reached_block_separately() {
    let fake = portfolios(LEDGER);
    let overview = fake.client().overview().unwrap();
    let networks = &overview.portfolios[0].networks;
    assert_eq!(networks.len(), 2);
    for network in networks {
        assert!(network.synced);
        assert_eq!(
            network.last_sync,
            Some(LastSync {
                time: "2023-11-14T22:30:00Z".into(),
                block: "0000000000000000000000000000000000000000000000000000000000000000".into(),
                height: 800002,
                block_time: "2023-11-14T22:13:20Z".into(),
            })
        );
    }
}

#[test]
fn a_synced_zero_has_metadata_while_a_network_that_never_synced_has_none() {
    for reply in [PARTIAL, ZERO] {
        let fake = portfolios(reply);
        let overview = fake.client().overview().unwrap();
        let networks = &overview.portfolios[0].networks;
        assert!(networks[0].synced);
        assert_eq!(networks[0].last_sync.as_ref().unwrap().height, 800002);
        assert!(!networks[1].synced);
        assert_eq!(networks[1].last_sync, None);
    }
    let fake = portfolios(ZERO);
    assert_eq!(
        fake.client().overview().unwrap().portfolios[0].networks[0]
            .balance
            .total,
        0
    );
}

#[test]
fn even_a_never_synced_network_must_include_the_nullable_last_sync_field() {
    let mut reply: Value = serde_json::from_str(PARTIAL).unwrap();
    reply["portfolios"][0]["networks"][1]
        .as_object_mut()
        .unwrap()
        .remove("lastsync");
    assert_invalid(&reply);
}

#[test]
fn last_sync_presence_must_agree_with_the_existing_synced_flag() {
    for synced in [false, true] {
        let mut reply: Value = serde_json::from_str(LEDGER).unwrap();
        reply["portfolios"][0]["networks"][0]["synced"] = json!(synced);
        if synced {
            reply["portfolios"][0]["networks"][0]["lastsync"] = Value::Null;
        }
        assert_invalid(&reply);
    }
}

#[test]
fn last_sync_metadata_requires_all_four_nonnullable_fields() {
    for field in ["time", "block", "height", "blocktime"] {
        for missing in [true, false] {
            let mut reply: Value = serde_json::from_str(LEDGER).unwrap();
            let sync = &mut reply["portfolios"][0]["networks"][0]["lastsync"];
            if missing {
                sync.as_object_mut().unwrap().remove(field);
            } else {
                sync[field] = Value::Null;
            }
            assert_invalid(&reply);
        }
    }
}

#[test]
fn the_sync_and_block_times_must_be_valid_whole_second_utc_timestamps() {
    for field in ["time", "blocktime"] {
        for time in [
            "",
            "2023-02-29T22:30:00Z",
            "2024-04-31T22:30:00Z",
            "0000-01-01T00:00:00Z",
            "2023-11-14T24:00:00Z",
            "2023-11-14T22:60:00Z",
            "2023-11-14T22:30:61Z",
            "2023-11-14T22:30:60Z",
            "2023-11-14T22:30:00+00:00",
            "2023-11-14T22:30:00.1Z",
            "2023-11-14T22:30:00z",
            "2023-11-14 22:30:00Z",
            "2023-11-14T22:30:00Zextra",
            "é023-11-14T22:30:00Z",
        ] {
            let mut reply: Value = serde_json::from_str(LEDGER).unwrap();
            reply["portfolios"][0]["networks"][0]["lastsync"][field] = json!(time);
            assert_invalid(&reply);
        }
    }
}

#[test]
fn a_valid_leap_day_and_leap_second_are_preserved() {
    let mut reply: Value = serde_json::from_str(LEDGER).unwrap();
    reply["portfolios"][0]["networks"][0]["lastsync"]["time"] = json!("2024-02-29T00:00:00Z");
    reply["portfolios"][0]["networks"][0]["lastsync"]["blocktime"] = json!("2016-12-31T23:59:60Z");
    let fake = portfolios(&reply.to_string());
    let overview = fake.client().overview().unwrap();
    let sync = overview.portfolios[0].networks[0]
        .last_sync
        .as_ref()
        .unwrap();
    assert_eq!(sync.time, "2024-02-29T00:00:00Z");
    assert_eq!(sync.block_time, "2016-12-31T23:59:60Z");
}

#[test]
fn a_sync_time_before_its_block_time_is_preserved_despite_clock_skew() {
    let mut reply: Value = serde_json::from_str(LEDGER).unwrap();
    reply["portfolios"][0]["networks"][0]["lastsync"]["time"] = json!("2023-01-01T00:00:00Z");
    let fake = portfolios(&reply.to_string());
    let overview = fake.client().overview().unwrap();
    let sync = overview.portfolios[0].networks[0]
        .last_sync
        .as_ref()
        .unwrap();
    assert_eq!(sync.time, "2023-01-01T00:00:00Z");
    assert_eq!(sync.block_time, "2023-11-14T22:13:20Z");
}

#[test]
fn a_sync_time_in_the_future_is_not_refused_as_stale_or_invalid() {
    let mut reply: Value = serde_json::from_str(LEDGER).unwrap();
    reply["portfolios"][0]["networks"][0]["lastsync"]["time"] = json!("9999-12-31T23:59:59Z");
    let fake = portfolios(&reply.to_string());
    assert_eq!(
        fake.client().overview().unwrap().portfolios[0].networks[0]
            .last_sync
            .as_ref()
            .unwrap()
            .time,
        "9999-12-31T23:59:59Z"
    );
}

#[test]
fn a_block_hash_requires_exactly_64_hexadecimal_digits() {
    for hash in [
        "",
        "000000000000000000000000000000000000000000000000000000000000000",
        "000000000000000000000000000000000000000000000000000000000000000g",
    ] {
        let mut reply: Value = serde_json::from_str(LEDGER).unwrap();
        reply["portfolios"][0]["networks"][0]["lastsync"]["block"] = json!(hash);
        assert_invalid(&reply);
    }
}

#[test]
fn block_heights_must_fit_the_unsigned_block_height_type() {
    for height in [
        json!(-1),
        json!(4294967296_u64),
        json!(1.5),
        json!("800002"),
    ] {
        let mut reply: Value = serde_json::from_str(LEDGER).unwrap();
        reply["portfolios"][0]["networks"][0]["lastsync"]["height"] = height;
        assert_invalid(&reply);
    }
}

#[test]
fn two_portfolios_on_the_same_network_keep_their_own_last_sync() {
    let mut reply: Value = serde_json::from_str(LEDGER).unwrap();
    let mut second = reply["portfolios"][0].clone();
    second["portfolio"] = json!(1);
    second["active"] = json!(false);
    second["networks"][0]["lastsync"]["time"] = json!("2020-01-01T00:00:00Z");
    second["networks"][0]["lastsync"]["height"] = json!(600000);
    reply["portfolios"].as_array_mut().unwrap().push(second);
    let fake = portfolios(&reply.to_string());
    let overview = fake.client().overview().unwrap();
    assert_eq!(
        overview.portfolios[0].networks[0]
            .last_sync
            .as_ref()
            .unwrap()
            .time,
        "2023-11-14T22:30:00Z"
    );
    assert_eq!(
        overview.portfolios[0].networks[0]
            .last_sync
            .as_ref()
            .unwrap()
            .height,
        800002
    );
    assert_eq!(
        overview.portfolios[1].networks[0]
            .last_sync
            .as_ref()
            .unwrap()
            .time,
        "2020-01-01T00:00:00Z"
    );
    assert_eq!(
        overview.portfolios[1].networks[0]
            .last_sync
            .as_ref()
            .unwrap()
            .height,
        600000
    );
}
