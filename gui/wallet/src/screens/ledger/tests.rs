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
            "0.00025000 btc",
            "0.00015000 btc",
            "0.00008000 btc",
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

#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_receipt_leads_with_our_address_and_leaves_the_payers_return_in_outputs() {
    let rows = ledger_rows();
    let mut receipt = rows[3].clone();
    receipt.nonstandard_inputs.clear();
    receipt
        .other_portfolios
        .clone_from(&rows[1].other_portfolios);
    receipt
        .other_inputs
        .insert("17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo".into(), 90_000);
    receipt
        .other_outputs
        .insert("17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo".into(), 39_000);
    receipt.fee = 1000;
    let (_page, register) = view("btc", Unit::Sat, vec![receipt].into(), None);
    let inspector = register.inspector_tabs.parent().unwrap();
    let text = labels(&inspector);
    assert!(text.iter().any(|label| label == "+50 000 sat"));
    assert!(
        text.windows(4)
            .any(|line| line == ["Received at", "bip44/0/0", "From", "wallet1 · portfolio3"])
    );
    assert!(!text.iter().any(|label| label == "39 000 sat"));
    register.inspector_tabs.set_active_name(Some("outputs"));
    let text = labels(&inspector);
    let amounts: Vec<_> = text
        .iter()
        .filter(|s| s.ends_with(" sat"))
        .map(String::as_str)
        .collect();
    assert_eq!(amounts, ["50 000 sat", "39 000 sat"]);
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn more_recipients_opens_the_full_outputs_for_the_same_payment() {
    let mut rows = ledger_rows();
    let payment = &mut std::rc::Rc::make_mut(&mut rows)[1];
    payment
        .other_outputs
        .insert("1BoatSLRHtKNngkdXEeobR76b53LETtpyT".into(), 3000);
    payment
        .other_inputs
        .insert("1BoatSLRHtKNngkdXEeobR76b53LETtpyT".into(), 9000);
    let (_page, register) = view("btc", Unit::Sat, rows, None);
    register.selection.set_selected(1);
    let inspector = register.inspector_tabs.parent().unwrap();
    let text = labels(&inspector);
    // The two workshop payments total 25,000 + 15,000 sat.
    assert!(
        text.windows(3)
            .any(|line| line == ["Paid to", "Repair Workshop", "40 000 sat"])
    );
    assert!(!text.iter().any(|label| label == "3 000 sat"));
    let more = widgets::<gtk::Button>(&inspector)
        .into_iter()
        .find(|button| button.label().as_deref() == Some("View 1 more in Outputs"))
        .unwrap();
    more.emit_clicked();
    assert_eq!(
        register.inspector_tabs.active_name().as_deref(),
        Some("outputs")
    );
    assert_eq!(register.selection.selected(), 1);
    assert!(labels(&inspector).iter().any(|s| s == "3 000 sat"));
}

#[gtk::test]
#[ignore = "requires an isolated display"]
async fn a_long_contact_name_wraps_without_splitting_the_payment_amount() {
    let mut rows = ledger_rows();
    let payment = &mut std::rc::Rc::make_mut(&mut rows)[1];
    let contact = payment.contacts.values_mut().next().unwrap();
    contact.label = "European Operations and Overseas Infrastructure Maintenance Services".into();
    let (page, register) = view("btc", Unit::Coin, rows, None);
    register.selection.set_selected(1);
    let window = adw::Window::builder()
        .content(&page)
        .default_width(1150)
        .default_height(720)
        .build();
    window.present();
    glib::timeout_future(std::time::Duration::from_millis(100)).await;
    let inspector = register.inspector_tabs.parent().unwrap();
    let amount = widgets::<gtk::Label>(&inspector)
        .into_iter()
        .find(|label| label.text() == "0.00040000 btc")
        .unwrap();
    assert_eq!(amount.layout().line_count(), 1);
    assert_eq!(inspector.width(), 340);
    window.close();
}
