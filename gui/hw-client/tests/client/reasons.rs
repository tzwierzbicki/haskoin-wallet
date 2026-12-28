use hw_client::{Error, FailedNetwork, Reason};
use serde::Deserialize;

use super::{CONFIG_ARGS, FakeHw};

// These are the synthetic stdout captures from hw's JsonReason and JsonSync specs.
#[test]
fn command_failures_keep_their_reason_network_and_sentence() {
    let examples = [
        (
            include_str!("../fixtures/reasons/reason-notsetup.json"),
            Some(Reason::NotSetup),
            None,
            "hw is not set up yet: there is no configuration file at /home/example/.hw/config.toml.",
        ),
        (
            include_str!("../fixtures/reasons/reason-invalidconfig.json"),
            Some(Reason::InvalidConfig),
            None,
            "The configuration file /home/example/.hw/config.toml could not be read, at line 1:",
        ),
        (
            include_str!("../fixtures/reasons/reason-databasebusy.json"),
            Some(Reason::DatabaseBusy),
            None,
            "The database is in use by another hw command; try again when it has finished",
        ),
        (
            include_str!("../fixtures/reasons/reason-databaseincompatible.json"),
            Some(Reason::DatabaseIncompatible),
            None,
            "The database is at version 6, newer than the version 5 of this hw",
        ),
        (
            include_str!("../fixtures/reasons/reason-databasedamaged.json"),
            Some(Reason::DatabaseDamaged),
            None,
            "The database /home/example/.hw/portfolios.sqlite is damaged:",
        ),
        (
            include_str!("../fixtures/reasons/reason-hiddennetwork.json"),
            Some(Reason::HiddenNetwork),
            None,
            "The network btctest4 is hidden. hw shows btc and bch.",
        ),
        (
            include_str!("../fixtures/reasons/reason-noserver.json"),
            Some(Reason::NoServer),
            None,
            "None of the networks btc and bch has a server to ask about its chain.",
        ),
        (
            include_str!("../fixtures/reasons/reason-cancelled.json"),
            Some(Reason::Cancelled),
            None,
            "Cancelled: the input ended before the answer. In a script, --yes answers this question.",
        ),
        (
            include_str!("../fixtures/reasons/reason-declined.json"),
            Some(Reason::Declined),
            None,
            "Nothing was deleted",
        ),
        (
            include_str!("../fixtures/reasons/reason-syncfirst.json"),
            Some(Reason::SyncFirst),
            None,
            "The addresses of portfolio1 on btc were never synced: the statement could miss their transactions. Run hw sync first",
        ),
        (
            include_str!("../fixtures/reasons/partial-sync-bch.json"),
            Some(Reason::ServerDown),
            Some("bch"),
            "The store at http://127.0.0.1:1/bch/ answered with an error hw could not read: HTTP 502.",
        ),
        (
            include_str!("../fixtures/reasons/reason-serverdown-fees.json"),
            Some(Reason::ServerDown),
            Some("bch"),
            "The store at http://127.0.0.1:1/bch/ answered with an error hw could not read: HTTP 502.",
        ),
        (
            include_str!("../fixtures/reasons/reason-wrongnetwork-bch.json"),
            Some(Reason::WrongNetwork),
            Some("bch"),
            "The store at http://127.0.0.1:1/btc/ serves \"btc\", not bch. Check the key host-bch of the configuration file",
        ),
        (
            include_str!("../fixtures/reasons/reason-none-arguments.json"),
            None,
            None,
            "--new-chain goes with --network: it follows the new chain of the store of one network",
        ),
    ];

    for (json, reason, network, sentence) in examples {
        let fake = FakeHw::serving(&[(CONFIG_ARGS, json, 1)]);
        let error = fake.client().overview().unwrap_err();
        assert_eq!(error.reason(), reason, "{sentence}");
        assert_eq!(error.network(), network, "{sentence}");
        assert!(
            error
                .message()
                .is_some_and(|message| message.starts_with(sentence)),
            "{sentence}"
        );
    }
}

#[derive(Deserialize)]
struct SyncAnswer {
    notsynced: Vec<FailedNetwork>,
    syncres: Vec<serde_json::Value>,
}

#[test]
fn sync_failures_leave_successful_networks_in_the_result() {
    let reply: SyncAnswer =
        serde_json::from_str(include_str!("../fixtures/reasons/partial-sync.json")).unwrap();

    assert_eq!(reply.syncres.len(), 1);
    assert_eq!(reply.syncres[0]["network"], "btc");
    assert_eq!(reply.syncres[0]["balance"]["total"], 50_000);
    let [failed] = reply.notsynced.as_slice() else {
        panic!("Expected one failed network");
    };
    assert_eq!(failed.network(), "bch");
    assert_eq!(failed.reason(), Some(Reason::ServerDown));
    assert_eq!(
        failed.message(),
        "The store at http://127.0.0.1:1/bch/ answered with an error hw could not read: HTTP 502. The server behind this address is down or too busy: try again later."
    );
    assert_eq!(
        format!("{failed:?}"),
        "FailedNetwork { network: \"bch\", reason: Some(ServerDown) }"
    );
}

#[test]
fn a_failed_network_keeps_its_reason_and_message() {
    let examples = [
        (
            include_str!("../fixtures/reasons/reason-servernotready.json"),
            Some(Reason::ServerNotReady),
            "btc",
            "The store at http://127.0.0.1:1/btc/ has reached block 799901 of btc only, and the wallet synced as far as block 800002.",
        ),
        (
            include_str!("../fixtures/reasons/reason-otherchain.json"),
            Some(Reason::OtherChain),
            "btc",
            "The store at http://127.0.0.1:1/btc/ is on another chain of btc than the wallet synced with:",
        ),
        (
            include_str!("../fixtures/reasons/reason-wrongnetwork.json"),
            Some(Reason::WrongNetwork),
            "bch",
            "The store at http://127.0.0.1:1/btc/ serves \"btc\", not bch. Check the key host-bch of the configuration file",
        ),
        (
            include_str!("../fixtures/reasons/reason-none-sync.json"),
            None,
            "bch",
            "There is no haskoin-store at http://127.0.0.1:1/bch/: the server answered its health check with 404 Not Found.",
        ),
    ];

    for (json, reason, network, sentence) in examples {
        let reply: SyncAnswer = serde_json::from_str(json).unwrap();
        let [failed] = reply.notsynced.as_slice() else {
            panic!("Expected one failed network");
        };
        assert_eq!(failed.network(), network);
        assert_eq!(failed.reason(), reason);
        assert!(failed.message().starts_with(sentence));
    }
}

#[test]
fn an_unrecognized_reason_keeps_the_sentence_without_selecting_an_action() {
    let json = r#"{"type":"error","reason":"newcode","network":"btcreg","error":"Please wait.\nThen try again."}"#;
    let fake = FakeHw::serving(&[(CONFIG_ARGS, json, 1)]);
    let error = fake.client().overview().unwrap_err();
    assert_eq!(error.reason(), None);
    assert_eq!(error.network(), Some("btcreg"));
    assert_eq!(error.message(), Some("Please wait.\nThen try again."));

    let row: FailedNetwork = serde_json::from_str(
        r#"{"reason":"newcode","network":"btcreg","error":"Please wait.\nThen try again.","newkey":true}"#,
    )
    .unwrap();
    assert_eq!(row.reason(), None);
    assert_eq!(row.network(), "btcreg");
    assert_eq!(row.message(), "Please wait.\nThen try again.");
}

#[test]
fn a_malformed_failure_keeps_the_generic_exit_error() {
    let cases = [
        r#"{"type":"error","reason":"notsetup"}"#,
        r#"{"type":"error","error":null,"reason":"notsetup"}"#,
        r#"{"type":"error","error":" ","reason":"notsetup"}"#,
        r#"{"type":"error","error":"First\u0000second","reason":"notsetup"}"#,
        r#"{"type":"error","error":"Fixture detail","reason":null}"#,
        r#"{"type":"error","error":"Fixture detail","reason":42}"#,
        r#"{"type":"error","error":"Fixture detail","reason":"serverdown"}"#,
        r#"{"type":"error","error":"Fixture detail","network":null,"reason":"serverdown"}"#,
        r#"{"type":"error","error":"Fixture detail","network":"--btc","reason":"serverdown"}"#,
        r#"{"type":"error","error":"Fixture detail","network":"btc","reason":"notsetup"}"#,
        r#"{"type":"error","error":"Fixture detail","network":"btc","reason":"otherchain"}"#,
    ];
    for json in cases {
        let fake = FakeHw::serving(&[(CONFIG_ARGS, json, 1)]);
        let error = fake.client().overview().unwrap_err();
        assert!(
            matches!(
                error,
                Error::Exit {
                    command: "showconfig",
                    code: Some(1)
                }
            ),
            "{json}"
        );
        assert_eq!(error.reason(), None);
        assert_eq!(error.message(), None);
        assert_eq!(error.network(), None);
    }
}

#[test]
fn a_success_exit_with_an_error_payload_is_an_invalid_response() {
    let json = include_str!("../fixtures/reasons/reason-notsetup.json");
    let fake = FakeHw::serving(&[(CONFIG_ARGS, json, 0)]);
    let error = fake.client().overview().unwrap_err();
    assert!(matches!(
        error,
        Error::InvalidResponse {
            command: "showconfig"
        }
    ));
    assert_eq!(error.reason(), None);
}

#[test]
fn a_failed_network_requires_a_network_and_a_message() {
    let cases = [
        r#"{"error":"Fixture detail","reason":"serverdown"}"#,
        r#"{"network":"btc","reason":"serverdown"}"#,
        r#"{"network":"btc","error":{},"reason":"serverdown"}"#,
        r#"{"network":"btc","error":"Fixture detail","reason":null}"#,
        r#"{"network":"btc","error":"Fixture detail","reason":"notsetup"}"#,
    ];
    for json in cases {
        assert!(
            serde_json::from_str::<FailedNetwork>(json).is_err(),
            "{json}"
        );
    }
}
