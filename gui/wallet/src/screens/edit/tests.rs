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

// A contact can use a tag from another record without saving when a row is picked.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn choosing_a_contact_tag_only_fills_the_optional_field() {
    let wallet = Wallet::open("win.contacts").await;
    let form = wallet.form("new-contact").await;
    let menu = &widgets::<gtk::MenuButton>(&form)[0];
    wait_for(|| menu.is_sensitive()).await;
    let tag = &widgets::<gtk::Entry>(&form)[2];
    assert!(tag.text().is_empty());
    menu.popup();
    let list = &widgets::<gtk::ListView>(menu)[0];
    wait_for(|| list.is_mapped()).await;
    list.emit_by_name::<()>("activate", &[&0u32]);
    assert_eq!(tag.text(), "sales");
    assert!(!menu.is_active());
    assert!(!wallet.calls().contains("newcontact "));
    tag.set_text("");
    assert!(tag.text().is_empty());
}

// Only tags directly on the transaction should be excluded, even if the contact is tagged.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_contact_tag_can_also_be_added_to_the_transaction() {
    let mut tags = crate::test_support::tags();
    tags[0].name = "repairs".into();
    tags[1].name = "vendor".into();
    tags[1].color = Some("cyan".into());
    let tx = &support::ledger_rows()[1];
    let mut form = Form::transaction("tag", &directory_portfolio(), "btc", tx).unwrap();
    form.picker.take().unwrap().populate(&tags);
    let list = &widgets::<gtk::ListView>(&form.fields)[0];
    assert_eq!(list.model().unwrap().n_items(), 1);
    let entry = &widgets::<gtk::Entry>(&form.fields)[0];
    entry.set_text("REPAIRS");
    assert!(!form.submit.is_sensitive());
    list.emit_by_name::<()>("activate", &[&0u32]);
    assert!(form.submit.is_sensitive());
    assert_eq!(
        entry
            .icon_tooltip_text(gtk::EntryIconPosition::Primary)
            .as_deref(),
        Some("cyan")
    );
    assert_eq!(
        (form.read)(),
        hw_client::Edit::Tag {
            record: hw_client::Record::Transaction {
                network: "btc".into(),
                id: "a94ab55b668b0e2b42edd7d2dcead11137f4b8431d6816245da1b004f83836b1".into(),
            },
            tag: "vendor".into(),
            add: true,
        }
    );
}

// A late lookup should recognise a typed name without replacing it or colouring a new name.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn typing_a_new_address_tag_clears_the_previous_colour() {
    let mut tags = crate::test_support::tags();
    tags[1].color = Some("yellow".into());
    let address = &support::unsynced_addresses()[0];
    let mut form = Form::address("tag", &directory_portfolio(), "btc", address).unwrap();
    let entry = &widgets::<gtk::Entry>(&form.fields)[0];
    entry.set_text("Utilities");
    form.picker.take().unwrap().populate(&tags);
    assert_eq!(entry.text(), "Utilities");
    assert!(
        entry
            .icon_paintable(gtk::EntryIconPosition::Primary)
            .is_some()
    );
    entry.set_text("garden");
    assert!(
        entry
            .icon_paintable(gtk::EntryIconPosition::Primary)
            .is_none()
    );
    assert_eq!(
        (form.read)(),
        hw_client::Edit::Tag {
            record: hw_client::Record::Address {
                network: "btc".into(),
                address: "bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc".into(),
            },
            tag: "garden".into(),
            add: true,
        }
    );
}

// Removing a blue tag should show blue in both places and send the plain name.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn remove_tag_shows_the_colour_in_the_menu_and_selection() {
    init();
    let address = &support::address_rows(false)[0];
    let form = Form::address("untag", &directory_portfolio(), "btc", address).unwrap();
    let window = adw::Window::builder().content(&form.fields).build();
    let choice = &widgets::<gtk::DropDown>(&form.fields)[0];
    let menu = &widgets::<gtk::Popover>(choice)[0];
    let blue = r##"<span foreground="#4784da">●</span> reserve"##;
    window.present();
    wait_for(|| {
        widgets::<gtk::Label>(choice)
            .iter()
            .any(|l| l.is_mapped() && l.label() == blue)
    })
    .await;
    menu.popup();
    wait_for(|| {
        widgets::<gtk::Label>(menu)
            .iter()
            .any(|l| l.is_mapped() && l.label() == blue)
    })
    .await;
    assert_eq!(
        (form.read)(),
        hw_client::Edit::Tag {
            record: hw_client::Record::Address {
                network: "btc".into(),
                address: "1BoatSLRHtKNngkdXEeobR76b53LETtpyT".into(),
            },
            tag: "reserve".into(),
            add: false,
        }
    );
    window.destroy();
}

// Selecting an existing tag should preserve its colour unless the user changes it.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn setting_up_an_existing_tag_starts_with_its_saved_colour() {
    let mut tags = crate::test_support::tags();
    tags[0].color = Some("green".into());
    let form = Form::tag("new-tag", None, &tags).unwrap();
    let list = &widgets::<gtk::ListView>(&form.fields)[0];
    list.emit_by_name::<()>("activate", &[&0u32]);
    assert_eq!(
        (form.read)(),
        hw_client::Edit::TagColor {
            tag: "sales".into(),
            color: Some("green".into()),
        }
    );
}

// Enter in a filtered list should pick the visible name, even when it was last in the directory.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn searching_the_tag_menu_selects_the_matching_name() {
    let mut tags = crate::test_support::tags();
    for name in [
        "books", "cafe", "food", "fuel", "garden", "gifts", "home", "rent", "travel",
    ] {
        let mut tag = tags[0].clone();
        tag.name = name.into();
        tags.push(tag);
    }
    let form = Form::tag("new-tag", None, &tags).unwrap();
    let search = &widgets::<gtk::SearchEntry>(&widgets::<gtk::MenuButton>(&form.fields)[0])[0];
    search.set_text("missing");
    search.emit_activate();
    assert!(!form.submit.is_sensitive());
    search.set_text("TIL");
    search.emit_activate();
    assert_eq!(widgets::<gtk::Entry>(&form.fields)[0].text(), "utilities");
}

// A failed read should leave a typed tag available for a single explicit submission.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn a_failed_tag_lookup_keeps_the_typed_name() {
    init();
    let address = &support::unsynced_addresses()[0];
    let mut form = Form::address("tag", &directory_portfolio(), "btc", address).unwrap();
    let fake = support::FakeHw::serving(&[("tags --json", "", 1)]);
    let entry = &widgets::<gtk::Entry>(&form.fields)[0];
    form.picker.take().unwrap().load(fake.client());
    entry.set_text("garden");
    wait_for(|| entry.placeholder_text().as_deref() == Some("Type a tag name")).await;
    assert_eq!(entry.text(), "garden");
    assert!(form.submit.is_sensitive());
}

// Searching by part of a name should keep the checkmark on the selected tag.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn searching_remove_tag_keeps_the_checkmark_on_the_matching_row() {
    init();
    let mut address = support::address_rows(false).remove(0);
    for name in [
        "books",
        "cafe",
        "food",
        "fuel",
        "garden",
        "gifts",
        "home",
        "rent",
        "tax",
        "travel-23",
    ] {
        address.tags.push(hw_client::Tag {
            name: name.into(),
            color: Some("green".into()),
        });
    }
    let form = Form::address("untag", &directory_portfolio(), "btc", &address).unwrap();
    let choice = &widgets::<gtk::DropDown>(&form.fields)[0];
    let menu = &widgets::<gtk::Popover>(choice)[0];
    let window = adw::Window::builder().content(&form.fields).build();
    choice.set_selected(10);
    window.present();
    wait_for(|| choice.is_mapped()).await;
    menu.popup();
    let search = &widgets::<gtk::SearchEntry>(menu)[0];
    wait_for(|| search.is_mapped()).await;
    search.set_text("23");
    let list = &widgets::<gtk::ListView>(menu)[0];
    wait_for(|| list.model().unwrap().n_items() == 1).await;
    let checked = widgets::<gtk::Image>(menu)
        .into_iter()
        .find(|i| i.is_mapped() && i.icon_name().as_deref() == Some("object-select-symbolic"))
        .unwrap();
    assert_eq!(
        checked
            .prev_sibling()
            .and_downcast::<gtk::Label>()
            .unwrap()
            .label(),
        r##"<span foreground="#23955d">●</span> travel-23"##
    );
    window.destroy();
}
