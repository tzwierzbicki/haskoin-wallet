use crate::test_support::{
    edit::Wallet,
    labels,
    receive::{Fixture, ISSUED},
    sync::wait_for,
    widgets,
};
use adw::prelude::*;

const CREATE: &str =
    "receive --in-wallet bc560f95 --in-portfolio 0 --network btc --type bip84 --json";

// Before the first sync, an empty network should open from the sidebar and offer its first address.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn an_empty_network_offers_a_first_address_without_issuing_one() {
    let fake = Fixture::new("bip84", ISSUED, 0);
    fake.empty();
    let wallet = fake.open_at(1400).await;
    assert!(wallet.new_address().is_sensitive());
    assert!(fake.writes().is_empty());
}

// Without a valid default, Create should wait for the user to choose a type.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn an_unreadable_default_requires_an_explicit_address_type() {
    let fake = Fixture::new("unknown", ISSUED, 0);
    let wallet = fake.open().await;
    let choice = wallet.choose_account().await;
    let create = Wallet::button(wallet.window.upcast_ref(), "Create");
    assert!(!create.is_sensitive());
    choice.set_active_name(Some("bip84"));
    assert!(create.is_sensitive());
    assert!(fake.writes().is_empty());
}

// Opening the inline options should preselect the configured type and let the user cancel without issuing.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn choosing_a_type_and_cancelling_creates_nothing() {
    let fake = Fixture::new("bip84", ISSUED, 0);
    let wallet = fake.open().await;
    assert!(wallet.window.lookup_action("receive").is_none());
    let choice = wallet.choose_account().await;
    assert!(wallet.window.visible_dialog().is_none());
    assert_eq!(choice.active_name().as_deref(), Some("bip84"));
    choice.set_active_name(Some("bip44"));
    Wallet::button(wallet.window.upcast_ref(), "Cancel").emit_clicked();
    wait_for(|| wallet.new_address().is_mapped()).await;
    assert!(fake.writes().is_empty());
}

// Switching to Change should hide creation, even if the account chooser was open.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn change_does_not_offer_address_creation() {
    let fake = Fixture::new("bip84", ISSUED, 0);
    let wallet = fake.open().await;
    let new = wallet.new_address();
    let choice = wallet.choose_account().await;
    let chain = widgets::<adw::ToggleGroup>(&wallet.window)
        .into_iter()
        .find(|group| group.active_name().as_deref() == Some("Receiving"))
        .unwrap();
    chain.set_active_name(Some("Change"));
    wait_for(|| !new.is_mapped() && !choice.is_mapped()).await;
    assert!(fake.writes().is_empty());
}

// The new address should open in Details even when a search hides it and a terminal issued a newer one.
#[gtk::test]
#[ignore = "requires an isolated display and clipboard"]
async fn creation_reveals_and_copies_the_exact_address_returned_by_hw() {
    let fake = Fixture::new("bip44", ISSUED, 0);
    let wallet = fake.open().await;
    widgets::<gtk::SearchEntry>(&wallet.window)[0].set_text("first");
    let choice = wallet.choose_account().await;
    choice.set_active_name(Some("bip84"));
    let create = Wallet::button(wallet.window.upcast_ref(), "Create");
    create.emit_clicked();
    create.emit_clicked();
    wallet.ready().await;
    assert_eq!(fake.writes(), [CREATE]);
    let copy = Wallet::icon(&wallet.window, "Copy Receiving address");
    wait_for(|| copy.is_mapped()).await;
    copy.emit_clicked();
    assert_eq!(
        copy.clipboard().read_text_future().await.unwrap().unwrap(),
        "bc1qqdensnp26rdechmq669tjk4s2wsyjr04nw3mc2"
    );
}

// A type filter should override the configured default and need no extra choice.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn a_filtered_account_creates_with_one_click() {
    let fake = Fixture::new("bip44", ISSUED, 0);
    let wallet = fake.open().await;
    wallet.type_filter().set_selected(2);
    wallet.new_address().emit_clicked();
    wallet.ready().await;
    assert_eq!(fake.writes(), [CREATE]);
}

// A single account should work offline even when the configured default is unavailable.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn a_single_account_creates_with_one_click() {
    let fake = Fixture::new("bip44", ISSUED, 0);
    fake.only_bip84();
    let wallet = fake.open().await;
    wallet.new_address().emit_clicked();
    wallet.ready().await;
    assert_eq!(fake.writes(), [CREATE]);
}

// When refresh omits a confirmed address, the notice should show it without another address's QR code.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn a_missing_new_row_shows_the_confirmed_address_and_no_unrelated_code() {
    let fake = Fixture::new("bip84", ISSUED, 0);
    fake.omit_new_address();
    let wallet = fake.open_at(1400).await;
    let shows_code = || {
        widgets::<gtk::DrawingArea>(&wallet.window)
            .iter()
            .any(|area| area.has_css_class("address-qr") && area.is_mapped())
    };
    wait_for(shows_code).await;
    wallet.type_filter().set_selected(2);
    wallet.new_address().emit_clicked();
    wallet.ready().await;
    assert!(widgets::<gtk::Label>(&wallet.window).iter().any(|label| {
        label.is_mapped()
            && label.text().contains("Address created")
            && label
                .text()
                .contains("bc1qqdensnp26rdechmq669tjk4s2wsyjr04nw3mc2")
    }));
    assert!(!shows_code());
    assert_eq!(fake.writes(), [CREATE]);
}

// Refusals and unreadable replies should both explain the outcome without repeating the command.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn failed_address_creation_shows_a_warning_without_retrying() {
    for (reply, code, explanation) in [
        (
            include_str!("../../../../hw-client/tests/fixtures/reasons/reason-databasebusy.json"),
            1,
            "The database is in use by another hw command; try again when it has finished",
        ),
        ("{}", 0, "Could not confirm"),
    ] {
        let fake = Fixture::new("bip84", reply, code);
        let wallet = fake.open().await;
        wallet.type_filter().set_selected(2);
        wallet.new_address().emit_clicked();
        wallet.ready().await;
        assert!(
            labels(&wallet.window)
                .iter()
                .any(|s| s.contains(explanation))
        );
        assert_eq!(fake.writes(), [CREATE]);
    }
}
