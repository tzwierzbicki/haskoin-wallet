use hw_client::{ContactHolder, Error};
use serde_json::{Value, json};

use super::support::{CONTACTS, FakeHw, TAGS};

#[test]
fn contacts_are_available_without_an_active_portfolio() {
    let fake = FakeHw::serving(&[("contacts --json", CONTACTS, 0)]);
    let rows = fake.client().contacts().unwrap();
    assert_eq!(rows.len(), 1);
    let contact = &rows[0];
    assert_eq!(contact.network, "btc");
    assert_eq!(contact.address, "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU");
    assert_eq!(contact.label, "Landlord");
    assert_eq!(contact.created, "2026-12-26T16:57:01Z");
    assert_eq!(contact.tags[0].name, "utilities");
    assert_eq!(contact.tags[0].color, None);
    assert_eq!(contact.own_address, None);
}

#[test]
fn a_contact_holder_keeps_its_actual_portfolio_and_path() {
    let mut reply: Value = serde_json::from_str(CONTACTS).unwrap();
    reply["groups"][0]["contacts"][0]["ownaddress"] =
        json!({"wallet":4,"portfolio":7,"type":"bip84","path":"/1/3"});
    let fake = FakeHw::serving(&[("contacts --json", &reply.to_string(), 0)]);
    assert_eq!(
        fake.client().contacts().unwrap()[0].own_address,
        Some(ContactHolder {
            wallet: 4,
            portfolio: 7,
            account_type: "bip84".into(),
            path: "/1/3".into(),
        })
    );
}

#[test]
fn the_same_address_text_on_two_networks_keeps_both_contacts_in_wallet_order() {
    let mut reply: Value = serde_json::from_str(CONTACTS).unwrap();
    reply["groups"][0]["network"] = json!("btctest4");
    reply["groups"][0]["contacts"][0]["address"] = json!("mhHhjvhZaqHfhghiCcyHsWmE9GjGNQoMih");
    let mut second = reply["groups"][0].clone();
    second["network"] = json!("btctest");
    second["contacts"][0]["label"] = json!("Test landlord");
    reply["groups"].as_array_mut().unwrap().push(second);
    let fake = FakeHw::serving(&[("contacts --json", &reply.to_string(), 0)]);
    let rows = fake.client().contacts().unwrap();
    assert_eq!(rows.len(), 2);
    assert_eq!(
        (&*rows[0].network, &*rows[0].label),
        ("btctest4", "Landlord")
    );
    assert_eq!(
        (&*rows[1].network, &*rows[1].label),
        ("btctest", "Test landlord")
    );
}

#[test]
fn tags_report_global_usage_without_an_active_portfolio() {
    let fake = FakeHw::serving(&[("tags --json", TAGS, 0)]);
    let rows = fake.client().tags().unwrap();
    assert_eq!(rows.len(), 2);
    assert_eq!(rows[0].name, "sales");
    assert_eq!(rows[0].color, None);
    assert!(!rows[0].locks_coins);
    assert_eq!(
        (rows[0].addresses, rows[0].contacts, rows[0].txs),
        (1, 0, 0)
    );
    assert_eq!(rows[1].name, "utilities");
    assert_eq!(
        (rows[1].addresses, rows[1].contacts, rows[1].txs),
        (0, 1, 0)
    );
}

#[test]
fn an_unused_locking_tag_keeps_its_color_and_zero_counts() {
    let fake = FakeHw::serving(&[(
        "tags --json",
        r#"{"type":"tags","tags":[{"name":"reserve","color":"blue","lockscoins":true,"addresses":0,"contacts":0,"txs":0}]}"#,
        0,
    )]);
    let rows = fake.client().tags().unwrap();
    assert_eq!(rows[0].name, "reserve");
    assert_eq!(rows[0].color.as_deref(), Some("blue"));
    assert!(rows[0].locks_coins);
    assert_eq!(
        (rows[0].addresses, rows[0].contacts, rows[0].txs),
        (0, 0, 0)
    );
}

#[test]
fn empty_global_directories_need_no_wallet() {
    let fake = FakeHw::serving(&[
        ("contacts --json", r#"{"type":"contacts","groups":[]}"#, 0),
        ("tags --json", r#"{"type":"tags","tags":[]}"#, 0),
    ]);
    assert!(fake.client().contacts().unwrap().is_empty());
    assert!(fake.client().tags().unwrap().is_empty());
}

#[test]
fn malformed_contact_rows_are_rejected() {
    for (field, value) in [
        ("address", json!("bitcoin:address?amount=1")),
        ("created", json!("")),
        ("tags", json!([{"name":"utilities","color":""}])),
        (
            "ownaddress",
            json!({"wallet":4,"portfolio":7,"type":"bip84","path":"/2/0"}),
        ),
        (
            "ownaddress",
            json!({"wallet":4,"portfolio":7,"type":"bip84","path":"/0/-1"}),
        ),
        (
            "ownaddress",
            json!({"wallet":4,"portfolio":7,"type":"bip84","path":"/0/00"}),
        ),
        (
            "ownaddress",
            json!({"wallet":4,"portfolio":7,"type":"","path":"/0/0"}),
        ),
        (
            "ownaddress",
            json!({"wallet":4,"type":"bip84","path":"/0/0"}),
        ),
    ] {
        let mut reply: Value = serde_json::from_str(CONTACTS).unwrap();
        reply["groups"][0]["contacts"][0][field] = value;
        let fake = FakeHw::serving(&[("contacts --json", &reply.to_string(), 0)]);
        assert!(matches!(
            fake.client().contacts(),
            Err(Error::InvalidResponse {
                command: "contacts"
            })
        ));
    }
}

// Each contact must retain the fields needed by the directory and inspector.
#[test]
fn required_contact_fields_cannot_disappear() {
    for field in ["address", "label", "created", "tags"] {
        let mut reply: Value = serde_json::from_str(CONTACTS).unwrap();
        reply["groups"][0]["contacts"][0]
            .as_object_mut()
            .unwrap()
            .remove(field);
        let fake = FakeHw::serving(&[("contacts --json", &reply.to_string(), 0)]);
        assert!(matches!(
            fake.client().contacts(),
            Err(Error::InvalidResponse {
                command: "contacts"
            })
        ));
    }
}

// The wallet supplies network names, account kinds and colours without a client palette.
#[test]
fn directories_preserve_new_wallet_metadata_without_a_client_allowlist() {
    let mut contacts: Value = serde_json::from_str(CONTACTS).unwrap();
    contacts["groups"][0]["network"] = json!("future1");
    contacts["groups"][0]["contacts"][0]["ownaddress"] =
        json!({"wallet":4,"portfolio":7,"type":"future","path":"/0/0"});
    contacts["groups"][0]["contacts"][0]["tags"][0]["color"] = json!("violet");
    let mut tags: Value = serde_json::from_str(TAGS).unwrap();
    tags["tags"][0]["color"] = json!("violet");
    let fake = FakeHw::serving(&[
        ("contacts --json", &contacts.to_string(), 0),
        ("tags --json", &tags.to_string(), 0),
    ]);
    let rows = fake.client().contacts().unwrap();
    assert_eq!(rows[0].network, "future1");
    assert_eq!(rows[0].own_address.as_ref().unwrap().account_type, "future");
    assert_eq!(rows[0].tags[0].color.as_deref(), Some("violet"));
    assert_eq!(
        fake.client().tags().unwrap()[0].color.as_deref(),
        Some("violet")
    );
}

#[test]
fn duplicate_contacts_and_network_groups_are_rejected() {
    for duplicate_group in [false, true] {
        let mut reply: Value = serde_json::from_str(CONTACTS).unwrap();
        if duplicate_group {
            let group = reply["groups"][0].clone();
            reply["groups"].as_array_mut().unwrap().push(group);
        } else {
            let contact = reply["groups"][0]["contacts"][0].clone();
            reply["groups"][0]["contacts"]
                .as_array_mut()
                .unwrap()
                .push(contact);
        }
        let fake = FakeHw::serving(&[("contacts --json", &reply.to_string(), 0)]);
        assert!(matches!(
            fake.client().contacts(),
            Err(Error::InvalidResponse {
                command: "contacts"
            })
        ));
    }
}

#[test]
fn an_invalid_contact_network_is_rejected_even_when_empty() {
    let fake = FakeHw::serving(&[(
        "contacts --json",
        r#"{"type":"contacts","groups":[{"network":"invalid network","contacts":[]}]}"#,
        0,
    )]);
    assert!(matches!(
        fake.client().contacts(),
        Err(Error::InvalidResponse {
            command: "contacts"
        })
    ));
}

#[test]
fn malformed_tag_settings_and_counts_are_rejected() {
    for (field, value) in [
        ("name", json!("")),
        ("color", json!("")),
        ("lockscoins", json!("yes")),
        ("addresses", json!(-1)),
        ("contacts", json!(1.5)),
        ("txs", json!(null)),
    ] {
        let mut reply: Value = serde_json::from_str(TAGS).unwrap();
        reply["tags"][0][field] = value;
        let fake = FakeHw::serving(&[("tags --json", &reply.to_string(), 0)]);
        assert!(matches!(
            fake.client().tags(),
            Err(Error::InvalidResponse { command: "tags" })
        ));
    }
}

#[test]
fn tag_fields_cannot_disappear_including_a_nullable_color() {
    for field in [
        "name",
        "color",
        "lockscoins",
        "addresses",
        "contacts",
        "txs",
    ] {
        let mut reply: Value = serde_json::from_str(TAGS).unwrap();
        reply["tags"][0].as_object_mut().unwrap().remove(field);
        let fake = FakeHw::serving(&[("tags --json", &reply.to_string(), 0)]);
        assert!(matches!(
            fake.client().tags(),
            Err(Error::InvalidResponse { command: "tags" })
        ));
    }
}

#[test]
fn duplicate_tag_names_are_rejected() {
    let mut reply: Value = serde_json::from_str(TAGS).unwrap();
    reply["tags"][1]["name"] = json!("sales");
    let fake = FakeHw::serving(&[("tags --json", &reply.to_string(), 0)]);
    assert!(matches!(
        fake.client().tags(),
        Err(Error::InvalidResponse { command: "tags" })
    ));
}

#[test]
fn global_directories_reject_the_wrong_reply_type() {
    let fake = FakeHw::serving(&[("contacts --json", TAGS, 0), ("tags --json", CONTACTS, 0)]);
    assert!(matches!(
        fake.client().contacts(),
        Err(Error::InvalidResponse {
            command: "contacts"
        })
    ));
    assert!(matches!(
        fake.client().tags(),
        Err(Error::InvalidResponse { command: "tags" })
    ));
}

#[test]
fn global_directory_failures_do_not_expose_command_details() {
    let fake = FakeHw::serving(&[
        (
            "contacts --json",
            r#"{"type":"error","error":"private contact"}"#,
            1,
        ),
        (
            "tags --json",
            r#"{"type":"error","error":"private tag"}"#,
            1,
        ),
    ]);
    assert_eq!(
        fake.client().contacts().unwrap_err().to_string(),
        "hw contacts reported an error."
    );
    assert_eq!(
        fake.client().tags().unwrap_err().to_string(),
        "hw tags reported an error."
    );
}
