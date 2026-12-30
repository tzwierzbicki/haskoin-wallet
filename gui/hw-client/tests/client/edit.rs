use hw_client::{Edit, Error, OutPoint, Reason, Record};
use serde_json::{Value, json};

use super::{
    receive_support::RECEIVED,
    support::{COINS, FakeHw, PENDING, scope},
};

// No wallet edit may fall back to the terminal portfolio when the selection is gone.
#[test]
fn wallet_edits_require_a_selection_before_starting_hw() {
    let fake = FakeHw::new("exit 91");
    let edit = Edit::Label {
        record: Record::Address {
            network: "btc".into(),
            address: "bc1qqdensnp26rdechmq669tjk4s2wsyjr04nw3mc2".into(),
        },
        label: "Rent".into(),
    };
    assert!(matches!(
        fake.client().edit(None, &edit),
        Err(Error::InvalidEdit)
    ));
}

// Clearing a label must send one empty argument for the correct network and address.
#[test]
fn clearing_a_label_keeps_the_empty_argument() {
    let fake = FakeHw::new(&format!(
        r#"
[ "$#" = 10 ] && [ "$*" = "label --in-wallet bc560f95 --in-portfolio 0 --network=btc --json -- bc1qqdensnp26rdechmq669tjk4s2wsyjr04nw3mc2 " ] || exit 91
cat <<'REPLY'
{RECEIVED}
REPLY"#
    ));
    let edit = Edit::Label {
        record: Record::Address {
            network: "btc".into(),
            address: "bc1qqdensnp26rdechmq669tjk4s2wsyjr04nw3mc2".into(),
        },
        label: "".into(),
    };
    assert_eq!(fake.client().edit(Some(scope(0, 0)), &edit).unwrap(), "");
}

// A successful-looking reply from another portfolio cannot confirm this label.
#[test]
fn an_address_reply_in_a_different_portfolio_leaves_the_result_uncertain() {
    let fake = FakeHw::serving(&[(
        "label --in-wallet bc560f95 --in-portfolio 1 --network=btc --json -- bc1qqdensnp26rdechmq669tjk4s2wsyjr04nw3mc2 ",
        RECEIVED,
        0,
    )]);
    let edit = Edit::Label {
        record: Record::Address {
            network: "btc".into(),
            address: "bc1qqdensnp26rdechmq669tjk4s2wsyjr04nw3mc2".into(),
        },
        label: String::new(),
    };
    let error = fake.client().edit(Some(scope(0, 1)), &edit).unwrap_err();
    assert!(matches!(error, Error::InvalidResponse { command: "label" }));
    assert!(!error.edit_refused());
}

// A pending transaction gets a tag by full unsigned hash, with no network option.
#[test]
fn a_pending_transaction_can_be_tagged_before_it_has_a_transaction_id() {
    let mut reply: Value = serde_json::from_str(PENDING).unwrap();
    reply["type"] = json!("labelledtxs");
    reply["edit"] = json!("tag");
    let fake = FakeHw::serving(&[(
        "tag --in-wallet bc560f95 --in-portfolio 2 --json -- 0000000000000000000000000000000000000000000000000000000000000007 Repairs",
        &reply.to_string(),
        0,
    )]);
    let edit = Edit::Tag {
        record: Record::Transaction {
            network: "btc".into(),
            id: "0000000000000000000000000000000000000000000000000000000000000007".into(),
        },
        tag: "Repairs".into(),
        add: true,
    };
    assert_eq!(fake.client().edit(Some(scope(1, 2)), &edit).unwrap(), "");
}

// A stale target must return its refusal without a second unscoped attempt.
#[test]
fn removing_a_tag_from_an_address_of_another_portfolio_is_refused_once() {
    let fake = FakeHw::new(
        r#"
printf '%s\n' "$*" >> "$0.calls"
echo '{"type":"error","reason":"notinportfolio","error":"Another portfolio holds this address."}'
exit 1"#,
    );
    let edit = Edit::Tag {
        record: Record::Address {
            network: "btc".into(),
            address: "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj".into(),
        },
        tag: "rent".into(),
        add: false,
    };
    let error = fake.client().edit(Some(scope(1, 2)), &edit).unwrap_err();
    assert!(error.edit_refused());
    assert_eq!(error.reason(), Some(Reason::NotInPortfolio));
    assert_eq!(
        error.message(),
        Some("Another portfolio holds this address.")
    );
    assert_eq!(
        std::fs::read_to_string(fake.directory.join("hw fixture.calls")).unwrap(),
        "untag --in-wallet bc560f95 --in-portfolio 2 --network=btc --json -- 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj rent\n"
    );
}

// Releasing a manual lock succeeds even if the tag still prevents spending the coin.
#[test]
fn unlocking_one_coin_preserves_a_separate_tag_lock() {
    let coins: Value = serde_json::from_str(COINS).unwrap();
    let reply = json!({
        "type":"coin", "account":{"wallet":1, "portfolio":2, "network":"btc", "type":"bip44"},
        "coin":coins["groups"][0]["coins"][1]
    });
    let fake = FakeHw::serving(&[(
        "unlockcoin --in-wallet bc560f95 --in-portfolio 2 --network=btc --json -- 0000000000000000000000000000000000000000000000000000000000000004:0",
        &reply.to_string(),
        0,
    )]);
    let edit = Edit::CoinLock {
        network: "btc".into(),
        outpoint: OutPoint {
            txid: "0000000000000000000000000000000000000000000000000000000000000004".into(),
            index: 0,
        },
        locked: false,
    };
    assert_eq!(fake.client().edit(Some(scope(1, 2)), &edit).unwrap(), "");
}

// A lost answer cannot justify a second attempt, even if hw exited successfully.
#[test]
fn a_truncated_coin_lock_reply_does_not_repeat_the_write() {
    let fake = FakeHw::new(
        r#"
printf '%s\n' "$*" >> "$0.calls"
echo '{"type":"coin"'
"#,
    );
    let edit = Edit::CoinLock {
        network: "btc".into(),
        outpoint: OutPoint {
            txid: "0000000000000000000000000000000000000000000000000000000000000003".into(),
            index: 1,
        },
        locked: true,
    };
    let error = fake.client().edit(Some(scope(1, 2)), &edit).unwrap_err();
    assert!(!error.edit_refused());
    assert_eq!(
        std::fs::read_to_string(fake.directory.join("hw fixture.calls")).unwrap(),
        "lockcoin --in-wallet bc560f95 --in-portfolio 2 --network=btc --json -- 0000000000000000000000000000000000000000000000000000000000000003:1\n"
    );
}

// Adding a contact must leave option-like labels literal and accept hw's CashAddr prefix.
#[test]
fn a_new_contact_keeps_its_label_and_network_without_a_wallet() {
    let fake = FakeHw::serving(&[(
        "newcontact --network=bch --tag=rent --json -- qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a --help",
        r#"{"type":"contact","network":"bch","contact":{"address":"bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a","created":"2026-12-29T12:47:30Z","label":"--help","tags":[{"name":"rent","color":null}]}}"#,
        0,
    )]);
    let edit = Edit::NewContact {
        network: "bch".into(),
        address: "qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a".into(),
        label: "--help".into(),
        tag: Some("rent".into()),
    };
    assert_eq!(fake.client().edit(None, &edit).unwrap(), "");
}

const LABEL_CONTACT: &str = include_str!("../fixtures/label-contact.json");
const LABEL_CONTACT_ARGS: &str =
    "label --contact --network=btc --json -- 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj Old savings";

// Even with a portfolio selected, rename only the contact and accept its existing tags.
#[test]
fn a_contact_label_never_targets_the_selected_wallet() {
    let fake = FakeHw::serving(&[(LABEL_CONTACT_ARGS, LABEL_CONTACT, 0)]);
    let edit = Edit::Label {
        record: Record::Contact {
            network: "btc".into(),
            address: "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj".into(),
        },
        label: "Old savings".into(),
    };
    assert_eq!(fake.client().edit(Some(scope(1, 2)), &edit).unwrap(), "");
}

// A wallet address or a different network, contact or label cannot confirm a contact edit.
#[test]
fn a_mismatched_reply_never_confirms_a_contact_rename() {
    let edit = Edit::Label {
        record: Record::Contact {
            network: "btc".into(),
            address: "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj".into(),
        },
        label: "Old savings".into(),
    };
    for reply in [
        RECEIVED.to_owned(),
        LABEL_CONTACT.replace("\"btc\"", "\"btctest4\""),
        LABEL_CONTACT.replace(
            "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj",
            "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU",
        ),
        LABEL_CONTACT.replace("Old savings", "Old label"),
    ] {
        let fake = FakeHw::serving(&[(LABEL_CONTACT_ARGS, &reply, 0)]);
        assert!(matches!(
            fake.client().edit(None, &edit),
            Err(Error::InvalidResponse { command: "label" })
        ));
    }
}

// A missing contact must be refused once, with no fallback to ordinary label.
#[test]
fn a_deleted_contact_cannot_turn_a_rename_into_a_wallet_edit() {
    let fake = FakeHw::new(
        r#"
printf '%s\n' "$*" >> "$0.calls"
echo '{"type":"error","error":"The address book has no contact 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj. hw contacts lists them."}'
exit 1"#,
    );
    let edit = Edit::Label {
        record: Record::Contact {
            network: "btc".into(),
            address: "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj".into(),
        },
        label: "--help".into(),
    };
    assert!(matches!(
        fake.client().edit(None, &edit),
        Err(Error::Command { .. })
    ));
    assert_eq!(
        std::fs::read_to_string(fake.directory.join("hw fixture.calls")).unwrap(),
        "label --contact --network=btc --json -- 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj --help\n"
    );
}

const TAG_CONTACT: &str = include_str!("../fixtures/tag-contact.json");
const UNTAG_CONTACT: &str = include_str!("../fixtures/untag-contact.json");
const TAG_CONTACT_ARGS: &str =
    "tag --contact --network=btc --json -- 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj Family";
const UNTAG_CONTACT_ARGS: &str =
    "untag --contact --network=btc --json -- 1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj family";

// A contact tag belongs to the shared address book even with a portfolio selected.
#[test]
fn tagging_a_contact_never_targets_a_wallet_address() {
    let fake = FakeHw::serving(&[(TAG_CONTACT_ARGS, TAG_CONTACT, 0)]);
    let edit = Edit::Tag {
        record: Record::Contact {
            network: "btc".into(),
            address: "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj".into(),
        },
        tag: "Family".into(),
        add: true,
    };
    assert_eq!(fake.client().edit(Some(scope(1, 2)), &edit).unwrap(), "");
}

// A contact can lose its last tag without a wallet or a portfolio.
#[test]
fn removing_the_last_contact_tag_works_without_a_wallet() {
    let fake = FakeHw::serving(&[(UNTAG_CONTACT_ARGS, UNTAG_CONTACT, 0)]);
    let edit = Edit::Tag {
        record: Record::Contact {
            network: "btc".into(),
            address: "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj".into(),
        },
        tag: "family".into(),
        add: false,
    };
    assert_eq!(fake.client().edit(None, &edit).unwrap(), "");
}

// A different record or a missing change cannot confirm a contact tag edit.
#[test]
fn a_contact_tag_requires_the_requested_assignment_on_the_same_contact() {
    let edit = Edit::Tag {
        record: Record::Contact {
            network: "btc".into(),
            address: "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj".into(),
        },
        tag: "Family".into(),
        add: true,
    };
    for reply in [
        RECEIVED.to_owned(),
        TAG_CONTACT.replace(r#""btc""#, r#""btctest4""#),
        TAG_CONTACT.replace(
            "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj",
            "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU",
        ),
        UNTAG_CONTACT.to_owned(),
    ] {
        let fake = FakeHw::serving(&[(TAG_CONTACT_ARGS, &reply, 0)]);
        assert!(matches!(
            fake.client().edit(Some(scope(1, 2)), &edit),
            Err(Error::InvalidResponse { command: "tag" })
        ));
    }
}

// Deleting a contact must use its exact address and network even with a selected wallet.
#[test]
fn confirmed_deletion_removes_only_the_contact() {
    let fake = FakeHw::serving(&[(
        "deletecontact --network=btc --yes --json -- 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU",
        r#"{"type":"contactdeleted","network":"btc","contact":{"address":"1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU","created":"2026-12-26T16:57:01Z","label":"Landlord","tags":[]}}"#,
        0,
    )]);
    let edit = Edit::DeleteContact {
        network: "btc".into(),
        address: "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU".into(),
    };
    assert_eq!(fake.client().edit(Some(scope(1, 2)), &edit).unwrap(), "");
}

// A successful tag lock can stop a pending payment, and that notice must reach the caller.
#[test]
fn locking_a_tag_returns_the_payment_notice_as_plain_text() {
    let fake = FakeHw::new(
        r#"
[ "$*" = 'tag --lock-coins --json -- rent' ] || exit 91
echo 'A pending payment uses a locked coin.' >&2
echo '{"type":"tags","tags":[{"addresses":1,"color":null,"contacts":0,"lockscoins":true,"name":"rent","txs":0}]}'
"#,
    );
    let edit = Edit::TagLock {
        tag: "rent".into(),
        locked: true,
    };
    assert_eq!(
        fake.client().edit(Some(scope(1, 2)), &edit).unwrap(),
        "A pending payment uses a locked coin."
    );
}

// A tag resembling an option must be refused before running hw.
#[test]
fn an_invalid_tag_cannot_turn_a_rename_into_a_merge() {
    let fake = FakeHw::new("exit 91");
    let edit = Edit::RenameTag {
        tag: "rent".into(),
        name: "--merge".into(),
    };
    let error = fake.client().edit(None, &edit).unwrap_err();
    assert!(matches!(error, Error::InvalidTag));
    assert!(error.edit_refused());
}

// A posted transaction can have a view on two visible networks of the same portfolio.
#[test]
fn a_shared_label_is_confirmed_on_both_networks() {
    let history: Value = serde_json::from_str(super::support::HISTORY).unwrap();
    let mut second = history["groups"][0]["txs"][0].clone();
    second["network"] = json!("btcreg");
    let reply = json!({
        "type":"labelledtxs","edit":"label","txs":[
            {"wallet":1,"portfolio":2,"network":"btc","tx":history["groups"][0]["txs"][0]},
            {"wallet":1,"portfolio":2,"network":"btcreg","tx":second}
        ]
    });
    let fake = FakeHw::serving(&[(
        "label --in-wallet bc560f95 --in-portfolio 2 --json -- a94ab55b668b0e2b42edd7d2dcead11137f4b8431d6816245da1b004f83836b1 Workshop payment",
        &reply.to_string(),
        0,
    )]);
    let edit = Edit::Label {
        record: Record::Transaction {
            network: "btcreg".into(),
            id: "a94ab55b668b0e2b42edd7d2dcead11137f4b8431d6816245da1b004f83836b1".into(),
        },
        label: "Workshop payment".into(),
    };
    assert_eq!(fake.client().edit(Some(scope(1, 2)), &edit).unwrap(), "");
}

// A tag can exist without a colour or any assignments.
#[test]
fn a_new_tag_can_be_set_up_without_a_colour() {
    let fake = FakeHw::serving(&[(
        "tag --color=none --json -- Sales",
        r#"{"type":"tags","tags":[{"addresses":0,"color":null,"contacts":0,"lockscoins":false,"name":"sales","txs":0}]}"#,
        0,
    )]);
    let edit = Edit::TagColor {
        tag: "Sales".into(),
        color: None,
    };
    assert_eq!(fake.client().edit(None, &edit).unwrap(), "");
}

// A rename must not opt in to merging two tags.
#[test]
fn a_tag_rename_never_merges_an_existing_tag() {
    let fake = FakeHw::serving(&[(
        "renametag --json -- sales receipts",
        r#"{"type":"tagrenamed","from":"sales","tag":{"addresses":1,"color":null,"contacts":0,"lockscoins":false,"name":"receipts","txs":0}}"#,
        0,
    )]);
    let edit = Edit::RenameTag {
        tag: "sales".into(),
        name: "receipts".into(),
    };
    assert_eq!(fake.client().edit(Some(scope(1, 2)), &edit).unwrap(), "");
}

// A reply naming another tag must not be reported as a successful deletion.
#[test]
fn deleting_a_tag_requires_confirmation_of_the_same_name() {
    let fake = FakeHw::serving(&[(
        "deletetag --yes --json -- sales",
        r#"{"type":"tagdeleted","tag":{"addresses":1,"color":null,"contacts":0,"lockscoins":false,"name":"receipts","txs":0}}"#,
        0,
    )]);
    let edit = Edit::DeleteTag {
        tag: "sales".into(),
    };
    assert!(matches!(
        fake.client().edit(None, &edit),
        Err(Error::InvalidResponse {
            command: "deletetag"
        })
    ));
}
