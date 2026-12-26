//! Run on a private display. The copy test uses that display's clipboard.

use super::{Unit, view};
use crate::test_support::{labels, ledger_rows, widgets};
use adw::prelude::*;
use gtk::glib;

#[gtk::test]
#[ignore = "requires an isolated display and clipboard"]
async fn copying_a_wrapped_transaction_id_preserves_every_character() {
    let (page, register) = view("btc", Unit::Coin, ledger_rows(), None);
    register.selection.set_selected(1);
    let copy = widgets::<gtk::Button>(&page)
        .into_iter()
        .find(|button| button.tooltip_text().as_deref() == Some("Copy Transaction ID"))
        .unwrap();
    copy.emit_clicked();
    let value = copy.clipboard().read_text_future().await.unwrap().unwrap();
    assert_eq!(
        value.as_str(),
        "a94ab55b668b0e2b42edd7d2dcead11137f4b8431d6816245da1b004f83836b1"
    );
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn each_payment_to_the_same_address_is_shown_once_in_order() {
    let (_page, register) = view("btc", Unit::Coin, ledger_rows(), None);
    register.selection.set_selected(1);
    register.inspector_tabs.set_active_name(Some("outputs"));
    let inspector = register.inspector_tabs.parent().unwrap();
    let text = labels(&inspector);
    assert!(text.iter().any(|label| label == "Repair Workshop"));
    let amounts: Vec<_> = text
        .iter()
        .filter(|label| label.ends_with(" btc"))
        .map(String::as_str)
        .collect();
    assert_eq!(
        amounts,
        [
            "0.00008000 btc",
            "0.00025000 btc",
            "0.00015000 btc",
            "0.00002000 btc",
            "0.00007000 btc",
            "0.00000000 btc",
            "0.00000000 btc"
        ]
    );
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn unsigned_and_replaced_payments_have_distinct_identifiers() {
    let (_page, register) = view("btc", Unit::Coin, ledger_rows(), None);
    let inspector = register.inspector_tabs.parent().unwrap();
    let draft = labels(&inspector);
    assert!(draft.iter().any(|s| s == "Unsigned transaction hash"));
    assert!(!draft.iter().any(|s| s == "Transaction ID"));
    assert!(draft.iter().any(|s| s == "Conflicted"));
    register.selection.set_selected(2);
    let replaced = labels(&inspector);
    assert!(replaced.iter().any(|s| s == "Replaced by"));
    assert!(
        replaced
            .iter()
            .any(|s| s == "a94ab55b668b0e2b42edd7d2dcead11137f4b8431d6816245da1b004f83836b1")
    );
    assert!(replaced.iter().any(|s| s == "Transaction ID"));
    assert!(!replaced.iter().any(|s| s == "Unsigned transaction hash"));
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn changing_units_keeps_the_selected_input_and_its_funding_details() {
    let rows = ledger_rows();
    let (_page, register) = view("btc", Unit::Coin, rows.clone(), None);
    register.selection.set_selected(1);
    register.inspector_tabs.set_active_name(Some("inputs"));
    let (_next_page, next) = view("btc", Unit::Sat, rows, Some(register));
    let text = labels(&next.inspector_tabs.parent().unwrap());
    for expected in [
        "Workshop payment",
        "Workshop funds",
        "bip44  /0/0",
        "50 000 sat",
        "Funding",
        "a16ab47fec4dadea83515835516e9240df6507475dd0f0c8cd4eba835cfd080e:0",
        "Nonstandard input",
    ] {
        assert!(
            text.iter().any(|label| label == expected),
            "Missing {expected}"
        );
    }
}

#[gtk::test]
#[ignore = "requires an isolated display"]
async fn changing_rows_and_tabs_keeps_the_inspector_width_fixed() {
    let (page, register) = view("btc", Unit::Coin, ledger_rows(), None);
    let window = adw::Window::builder()
        .content(&page)
        .default_width(1150)
        .default_height(720)
        .build();
    let split = register
        .inspector_tabs
        .ancestor(adw::OverlaySplitView::static_type())
        .and_downcast::<adw::OverlaySplitView>()
        .unwrap();
    let inspector = split.sidebar().unwrap();
    window.present();
    for (row, tab) in [
        (0, "summary"),
        (1, "outputs"),
        (1, "inputs"),
        (2, "summary"),
        (3, "inputs"),
    ] {
        register.selection.set_selected(row);
        register.inspector_tabs.set_active_name(Some(tab));
        glib::timeout_future(std::time::Duration::from_millis(100)).await;
        assert_eq!(inspector.width(), 340);
    }
    window.close();
}

#[test]
fn a_pending_payment_with_an_uncertain_handoff_is_not_shown_as_confirmed() {
    let rows = crate::test_support::support::ledger_rows();
    let mut tx = rows[0].clone();
    tx.txid = Some("0000000000000000000000000000000000000000000000000000000000000008".into());
    let pending = tx.pending.as_mut().unwrap();
    pending.signed = true;
    pending.conflicted = false;
    pending.online = true;
    let status = super::record::status(&tx);
    assert_eq!(status.detail, "May already be on the network");
    assert_eq!(status.class, "ledger-waiting");
}
