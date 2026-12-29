use super::Form;
use crate::{
    format::Unit,
    test_support::{
        directory_portfolio, edit::Wallet, init, labels, support, sync::wait_for, widgets,
    },
};
use adw::prelude::*;

// Cancelling deletion leaves both the contact and the original snapshot untouched.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn cancelling_deletion_does_not_run_hw() {
    let wallet = Wallet::open("win.contacts").await;
    let form = wallet.form("delete-contact").await;
    assert!(
        labels(&form)
            .iter()
            .any(|s| s == "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU")
    );
    Wallet::button(&form, "Cancel").emit_clicked();
    wait_for(|| wallet.window.visible_dialog().is_none()).await;
    assert_eq!(wallet.calls().matches("deletecontact ").count(), 0);
    assert_eq!(wallet.calls().matches("contacts --json").count(), 1);
}

// A lost reply must cause a fresh directory read, even if the user clicked twice.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn an_unconfirmed_deletion_refreshes_without_a_second_attempt() {
    let wallet = Wallet::open("win.contacts").await;
    let form = wallet.form("delete-contact").await;
    let submit = Wallet::button(&form, "Delete contact");
    submit.emit_clicked();
    submit.emit_clicked();
    wait_for(|| {
        labels(&form)
            .iter()
            .any(|s| s == "Could not confirm the change")
    })
    .await;
    wallet.ready().await;
    assert_eq!(wallet.calls().matches("deletecontact ").count(), 1);
    assert!(labels(&wallet.window).iter().any(|s| s == "0 contacts"));
    assert!(!submit.is_visible());
}

// A refused rename leaves the old name visible and shows hw's literal explanation.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn a_refused_rename_keeps_the_original_tag() {
    let wallet = Wallet::open("win.tags").await;
    let form = wallet.form("rename-tag").await;
    widgets::<gtk::Entry>(&form)[0].set_text("utilities");
    Wallet::button(&form, "Rename").emit_clicked();
    wait_for(|| labels(&form).iter().any(|s| s == "Change refused")).await;
    wallet.ready().await;
    assert!(
        labels(&form)
            .iter()
            .any(|s| s == "Tag <utilities> already exists.")
    );
    assert!(labels(&wallet.window).iter().any(|s| s == "sales"));
}

// Each colour name should have its ledger dot, with a hollow circle for None.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn the_tag_menu_previews_each_named_colour() {
    let wallet = Wallet::open("win.tags").await;
    let form = wallet.form("new-tag").await;
    let picker = &widgets::<gtk::DropDown>(&form)[0];
    let menu = &widgets::<gtk::Popover>(picker)[0];
    let dots: Vec<_> = widgets::<gtk::Label>(menu)
        .into_iter()
        .filter(|l| l.has_css_class("tag-swatch"))
        .collect();
    assert_eq!(dots.len(), 7);
    for (dot, (name, marker)) in dots.iter().zip([
        ("None", "○"),
        ("Red", r##"<span foreground="#d65054">●</span>"##),
        ("Green", r##"<span foreground="#23955d">●</span>"##),
        ("Yellow", r##"<span foreground="#dd9c18">●</span>"##),
        ("Blue", r##"<span foreground="#4784da">●</span>"##),
        ("Magenta", r##"<span foreground="#bf509d">●</span>"##),
        ("Cyan", r##"<span foreground="#07a8bd">●</span>"##),
    ]) {
        assert_eq!(dot.label(), marker);
        assert_eq!(
            dot.next_sibling()
                .and_downcast::<gtk::Label>()
                .unwrap()
                .text(),
            name
        );
    }
}

// Selecting Blue should show its dot in the closed field and check only Blue in the menu.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn the_colour_field_and_menu_follow_the_same_selection() {
    let wallet = Wallet::open("win.tags").await;
    let form = wallet.form("new-tag").await;
    let picker = &widgets::<gtk::DropDown>(&form)[0];
    picker.set_selected(4);
    let shown = || {
        widgets::<gtk::Label>(picker)
            .into_iter()
            .filter(|l| l.has_css_class("tag-swatch") && l.is_mapped())
            .map(|l| l.label())
            .collect::<Vec<_>>()
    };
    wait_for(|| !shown().is_empty()).await;
    assert_eq!(shown(), [r##"<span foreground="#4784da">●</span>"##]);
    let checked: Vec<_> = widgets::<gtk::Image>(picker)
        .into_iter()
        .filter(|i| {
            i.icon_name().as_deref() == Some("object-select-symbolic")
                && i.property::<bool>("visible")
        })
        .map(|i| {
            i.prev_sibling()
                .and_downcast::<gtk::Label>()
                .unwrap()
                .text()
        })
        .collect();
    assert_eq!(checked, ["Blue"]);
}

// The refreshed lock and a warning about a stopped payment must both be visible.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn locking_a_tag_preserves_the_pending_payment_notice() {
    let wallet = Wallet::open("win.tags").await;
    let form = wallet.form("lock-tag").await;
    Wallet::button(&form, "Lock coins").emit_clicked();
    wait_for(|| labels(&form).iter().any(|s| s == "Changes saved")).await;
    wallet.ready().await;
    assert!(
        labels(&form)
            .iter()
            .any(|s| s == "A pending payment can no longer be signed.")
    );
    assert!(labels(&wallet.window).iter().any(|s| s == "Unlock coins"));
}

// Even a programmatic edit request cannot use an address editor for a contact.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn a_contact_has_no_wallet_label_or_tag_editor() {
    let wallet = Wallet::open("win.contacts").await;
    for action in ["label", "tag", "untag"] {
        WidgetExt::activate_action(&wallet.window, "win.edit", Some(&action.to_variant())).unwrap();
        assert!(wallet.window.visible_dialog().is_none());
    }
}

// Change addresses take tags but cannot have a label.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn change_addresses_accept_only_tags() {
    init();
    let change = &support::address_rows(true)[0];
    let portfolio = directory_portfolio();
    assert!(Form::address("label", &portfolio, "btc", change).is_none());
    assert!(Form::address("tag", &portfolio, "btc", change).is_some());
}

// A pending payment's hold must never be treated as a manual lock.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_pending_payment_cannot_be_unlocked_as_a_coin() {
    init();
    let coin = &support::coin_rows()[2];
    assert!(
        Form::coin(
            "unlock-coin",
            &directory_portfolio(),
            "btc",
            coin,
            Unit::Sat
        )
        .is_none()
    );
}

// A hidden direction override blocks contact creation until the label is corrected.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn a_contact_label_can_be_corrected_before_submission() {
    let wallet = Wallet::open("win.contacts").await;
    let form = wallet.form("new-contact").await;
    let inputs = widgets::<gtk::Entry>(&form);
    inputs[0].set_text("1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ");
    inputs[1].set_text("Alice\u{202e}shop");
    let submit = Wallet::button(&form, "Add contact");
    assert!(!submit.is_sensitive());
    inputs[1].set_text("Alice’s shop");
    assert!(submit.is_sensitive());
}

// An address form must keep the portfolio and full address the user saw when it opened.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_receiving_label_is_bound_to_the_displayed_portfolio_and_address() {
    init();
    let portfolio = directory_portfolio();
    let mut rows = support::unsynced_addresses();
    let form = Form::address("label", &portfolio, "btc", &rows[0]).unwrap();
    drop(portfolio);
    rows.clear();
    let entry = &widgets::<gtk::Entry>(&form.fields)[0];
    assert_eq!(entry.text(), "Invoice 17");
    entry.set_text("Spring invoice");
    assert_eq!(
        form.scope,
        Some(hw_client::PortfolioScope {
            fingerprint: 0xbc560f95,
            wallet: 1,
            portfolio: 2
        })
    );
    assert_eq!(
        (form.read)(),
        hw_client::Edit::Label {
            record: hw_client::Record::Address {
                network: "btc".into(),
                address: "bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc".into()
            },
            label: "Spring invoice".into()
        }
    );
}
