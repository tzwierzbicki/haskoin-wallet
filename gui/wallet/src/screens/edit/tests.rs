use super::Form;
use crate::{
    format::Unit,
    screens::ledger::coins,
    state::coins::Filter,
    test_support::{edit::Wallet, funded_network, init, labels, support, sync::wait_for, widgets},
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

// Deleting a tag should refresh the list without replacing the unchanged navigation.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn deleting_a_tag_keeps_the_navigation_in_place() {
    let wallet = Wallet::open("win.tags").await;
    let sidebar = widgets::<gtk::ScrolledWindow>(&wallet.window)
        .into_iter()
        .find(|s| s.has_css_class("sidebar-surface"))
        .unwrap();
    let form = wallet.form("delete-tag").await;
    Wallet::button(&form, "Delete tag").emit_clicked();
    wait_for(|| labels(&wallet.window).iter().any(|s| s == "1 tag")).await;
    assert!(sidebar.root().is_some());
    assert!(!labels(&wallet.window).iter().any(|s| s == "sales"));
    assert_eq!(wallet.calls().matches("deletetag ").count(), 1);
}

// A save must block repeat edits without dimming the entire register.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn saving_a_colour_leaves_the_table_at_full_brightness() {
    let wallet = Wallet::open("win.tags").await;
    wallet.inspector().await;
    let table = &widgets::<gtk::ColumnView>(&wallet.window)[0];
    wallet.swatch("Blue").emit_clicked();
    assert!(table.is_sensitive());
    assert!(!wallet.swatch("Red").is_sensitive());
    wallet.ready().await;
    assert_eq!(wallet.tag_writes(), ["tag --color=blue --json -- sales"]);
}

// Enter should rename once and keep the same tag open when it moves to the second row.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn the_details_follow_a_renamed_tag_after_sorting() {
    let wallet = Wallet::open("win.tags").await;
    let entry = wallet.rename_tag().await;
    assert_eq!(entry.text(), "sales");
    entry.set_text("wages");
    entry.emit_activate();
    entry.emit_activate();
    wallet.ready().await;
    assert_eq!(wallet.calls().matches("renametag ").count(), 1);
    assert!(wallet.calls().contains("renametag --json -- sales wages\n"));
    assert_eq!(wallet.detail_name().await, "wages");
    assert!(
        !labels(&wallet.window)
            .iter()
            .any(|s| s.contains("Could not confirm"))
    );
}

// Enter should do nothing until the draft is a valid, distinct tag name.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn blank_invalid_and_case_only_tag_names_cannot_be_saved() {
    let wallet = Wallet::open("win.tags").await;
    let entry = wallet.rename_tag().await;
    let save = Wallet::icon(&entry.parent().unwrap(), "Save tag name");
    for name in ["sales", "", "two words", "SALES"] {
        entry.set_text(name);
        assert!(!save.is_sensitive());
        entry.emit_activate();
    }
    entry.set_text("sales-2");
    assert!(save.is_sensitive());
    assert!(entry.is_mapped());
    assert!(!wallet.calls().contains("renametag "));
}

// The colour should stay beside the draft and Cancel should restore the name without a write.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn cancelling_a_tag_rename_keeps_the_original_tag() {
    let wallet = Wallet::open("win.tags").await;
    wallet.set_tags(&support::TAGS.replacen("\"color\": null", "\"color\": \"green\"", 1));
    WidgetExt::activate_action(&wallet.window, "win.refresh", None).unwrap();
    wallet.ready().await;
    let entry = wallet.rename_tag().await;
    entry.set_text("wages");
    let dot = gtk::EntryIconPosition::Primary;
    assert!(entry.icon_paintable(dot).is_some());
    assert_eq!(entry.icon_tooltip_text(dot).as_deref(), Some("green"));
    Wallet::icon(&entry.parent().unwrap(), "Cancel").emit_clicked();
    assert_eq!(wallet.detail_name().await, "sales");
    assert!(!wallet.calls().contains("renametag "));
}

// A refused rename leaves the old name visible and shows hw's literal explanation.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn a_refused_rename_keeps_the_original_tag() {
    let wallet = Wallet::open("win.tags").await;
    let entry = wallet.rename_tag().await;
    entry.set_text("utilities");
    Wallet::icon(&entry.parent().unwrap(), "Save tag name").emit_clicked();
    wallet.ready().await;
    assert_eq!(wallet.detail_name().await, "sales");
    assert!(wallet.window.visible_dialog().is_none());
    assert!(
        labels(&wallet.window)
            .iter()
            .any(|s| s == "Change refused. Tag <utilities> already exists.")
    );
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

// While a rename is open, another setting must not save over the draft.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn a_tag_rename_disables_the_settings_until_the_next_refresh_or_cancel() {
    let wallet = Wallet::open("win.tags").await;
    let entry = wallet.rename_tag().await;
    entry.set_text("draft");
    assert!(!wallet.swatch("Blue").is_sensitive());
    assert!(!widgets::<gtk::Switch>(&wallet.window)[0].is_sensitive());
    WidgetExt::activate_action(&wallet.window, "win.refresh", None).unwrap();
    wallet.ready().await;
    assert_eq!(wallet.detail_name().await, "sales");
    assert!(wallet.swatch("Blue").is_sensitive());
    assert!(widgets::<gtk::Switch>(&wallet.window)[0].is_sensitive());
    assert!(!wallet.calls().contains("tag --"));
}

// Clicking the selected swatch should keep it selected without a write.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn choosing_the_current_colour_does_nothing() {
    let wallet = Wallet::open("win.tags").await;
    wallet.inspector().await;
    wallet.swatch("None").emit_clicked();
    assert!(wallet.swatch("None").is_active());
    assert!(!wallet.calls().contains("tag --"));
}

// Choosing a swatch should save once and show the new colour after refresh.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn a_tag_colour_saves_directly_from_details() {
    let wallet = Wallet::open("win.tags").await;
    wallet.inspector().await;
    assert!(wallet.swatch("None").is_active());
    wallet.swatch("Blue").emit_clicked();
    wallet.ready().await;
    assert_eq!(wallet.detail_name().await, "sales");
    assert!(wallet.window.visible_dialog().is_none());
    assert!(wallet.swatch("Blue").is_active());
    assert!(!wallet.swatch("None").is_active());
    assert_eq!(wallet.tag_writes(), ["tag --color=blue --json -- sales"]);
}

// Choosing None should remove the saved colour.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn the_empty_swatch_clears_a_tag_colour() {
    let wallet = Wallet::open("win.tags").await;
    wallet.set_tags(&support::TAGS.replacen("\"color\": null", "\"color\": \"green\"", 1));
    WidgetExt::activate_action(&wallet.window, "win.refresh", None).unwrap();
    wallet.ready().await;
    wallet.inspector().await;
    assert!(wallet.swatch("Green").is_active());
    wallet.swatch("None").emit_clicked();
    wallet.ready().await;
    assert_eq!(wallet.detail_name().await, "sales");
    assert!(wallet.swatch("None").is_active());
    assert_eq!(wallet.tag_writes(), ["tag --color=none --json -- sales"]);
}

// Cancelling the proposed change should leave the switch off without a write.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn cancelling_a_tag_lock_restores_the_switch() {
    let wallet = Wallet::open("win.tags").await;
    let pane = wallet.inspector().await;
    let confirm = wallet.lock_confirmation(&pane, "Lock coins").await;
    Wallet::icon(&pane, "Cancel").emit_clicked();
    wait_for(|| !confirm.is_mapped()).await;
    assert!(!widgets::<gtk::Switch>(&pane)[0].is_active());
    assert!(wallet.tag_writes().is_empty());
}

// Unlocking should require confirmation and leave the switch off after refresh.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn confirming_an_unlock_turns_off_the_tag_lock() {
    let wallet = Wallet::open("win.tags").await;
    wallet.lock_sales();
    WidgetExt::activate_action(&wallet.window, "win.refresh", None).unwrap();
    wallet.ready().await;
    let pane = wallet.inspector().await;
    assert!(widgets::<gtk::Switch>(&pane)[0].is_active());
    wallet
        .lock_confirmation(&pane, "Unlock coins")
        .await
        .emit_clicked();
    wallet.ready().await;
    assert_eq!(wallet.detail_name().await, "sales");
    assert!(!widgets::<gtk::Switch>(&wallet.window)[0].is_active());
    assert_eq!(wallet.tag_writes(), ["tag --unlock-coins --json -- sales"]);
}

// The refreshed lock and a warning about a stopped payment must both be visible.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn locking_a_tag_preserves_the_pending_payment_notice() {
    let wallet = Wallet::open("win.tags").await;
    let pane = wallet.inspector().await;
    wallet
        .lock_confirmation(&pane, "Lock coins")
        .await
        .emit_clicked();
    wallet.ready().await;
    assert_eq!(wallet.detail_name().await, "sales");
    assert!(widgets::<gtk::Switch>(&wallet.window)[0].is_active());
    assert_eq!(wallet.tag_writes(), ["tag --lock-coins --json -- sales"]);
    assert!(
        labels(&wallet.window)
            .iter()
            .any(|s| s == "Changes saved. A pending payment can no longer be signed.")
    );
}

// Enter should rename only the contact, once, and show the saved label after refresh.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn the_contact_pencil_saves_once_to_the_address_book() {
    let wallet = Wallet::open("win.contacts").await;
    let entry = wallet.edit_heading("Edit label").await;
    assert_eq!(entry.text(), "Landlord");
    entry.set_text("Rent office");
    entry.emit_activate();
    entry.emit_activate();
    wallet.ready().await;
    let calls = wallet.calls();
    assert_eq!(calls.matches("label ").count(), 1);
    assert!(calls.contains(
        "label --contact --network=btc --json -- 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU Rent office\n"
    ));
    assert_eq!(calls.matches("contacts --json").count(), 2);
    assert_eq!(wallet.detail_name().await, "Rent office");
    assert!(
        !labels(&wallet.window)
            .iter()
            .any(|s| s.contains("Could not confirm"))
    );
}

// Saving a blank label should leave the contact and its tags in the details.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn clearing_a_contact_label_keeps_the_address_and_tags() {
    let wallet = Wallet::open("win.contacts").await;
    let entry = wallet.edit_heading("Edit label").await;
    entry.set_text("");
    let save = Wallet::icon(&entry.parent().unwrap(), "Save label");
    assert!(save.is_sensitive());
    save.emit_clicked();
    wallet.ready().await;
    let pane = wallet.visible_inspector().await;
    let text = labels(&pane);
    for expected in [
        "Add label",
        "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU",
        "utilities",
    ] {
        assert!(text.iter().any(|s| s == expected), "{text:?}");
    }
    assert!(Wallet::icon(&pane, "Remove tag utilities").is_mapped());
    assert!(Wallet::icon(&pane, "Add tag").is_mapped());
}

// A locking tag suggested for a contact must not trigger a wallet address warning or edit.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn a_contact_can_take_a_locking_tag_without_a_wallet() {
    let wallet = Wallet::open("win.contacts").await;
    wallet.lock_sales();
    let pane = wallet.inspector().await;
    Wallet::icon(&pane, "Add tag").emit_clicked();
    assert!(labels(&pane).iter().any(|s| s == "Contact tag"));
    let list = &widgets::<gtk::ListView>(&pane)[0];
    wait_for(|| list.is_mapped() && list.model().unwrap().n_items() == 1).await;
    list.emit_by_name::<()>("activate", &[&0u32]);
    wallet.ready().await;
    assert_eq!(
        wallet.tag_writes(),
        ["tag --contact --network=btc --json -- 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU sales"]
    );
    let pane = wallet.visible_inspector().await;
    let chip = Wallet::icon(&pane, "Remove tag sales").parent().unwrap();
    assert!(chip.is_mapped());
    assert!(!widgets::<gtk::Image>(&chip).iter().any(|i| {
        i.icon_name().as_deref() == Some("changes-prevent-symbolic") && i.is_visible()
    }));
    assert!(Wallet::icon(&pane, "Remove tag utilities").is_mapped());
    assert_eq!(wallet.detail_name().await, "Landlord");
}

// Removing the last tag should leave the contact and its Add tag action visible.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn removing_the_last_contact_tag_keeps_the_contact_open() {
    let wallet = Wallet::open("win.contacts").await;
    let pane = wallet.inspector().await;
    Wallet::icon(&pane, "Remove tag utilities").emit_clicked();
    wallet.ready().await;
    assert!(wallet.calls().contains(
        "untag --contact --network=btc --json -- 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU utilities\n"
    ));
    let pane = wallet.visible_inspector().await;
    assert!(Wallet::icon(&pane, "Add tag").is_mapped());
    assert!(!labels(&pane).iter().any(|s| s == "utilities"));
    assert_eq!(wallet.detail_name().await, "Landlord");
}

// Opening a tag action should never discard an unfinished label.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn a_label_draft_disables_tag_actions_until_cancelled() {
    let wallet = Wallet::open("win.addresses").await;
    let entry = wallet.edit_heading("Edit label").await;
    entry.set_text("Unsaved");
    let pane = wallet.visible_inspector().await;
    let add = Wallet::icon(&pane, "Add tag");
    let remove = Wallet::icon(&pane, "Remove tag sales");
    assert!(!add.is_sensitive());
    assert!(!remove.is_sensitive());
    add.emit_clicked();
    assert!(entry.is_mapped());
    assert_eq!(entry.text(), "Unsaved");
    Wallet::icon(&pane, "Cancel").emit_clicked();
    assert!(add.is_sensitive());
    assert!(remove.is_sensitive());
}

// Only the tag form should be editable while the user is typing a tag.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn a_tag_draft_disables_the_pencil_and_removal_until_refresh() {
    let wallet = Wallet::open("win.contacts").await;
    let pane = wallet.inspector().await;
    Wallet::icon(&pane, "Add tag").emit_clicked();
    let input = &widgets::<gtk::Entry>(&pane)[0];
    input.set_text("draft");
    let pencil = Wallet::icon(&pane, "Edit label");
    assert!(!pencil.is_sensitive());
    assert!(!Wallet::icon(&pane, "Remove tag utilities").is_sensitive());
    pencil.emit_clicked();
    assert_eq!(input.text(), "draft");
    WidgetExt::activate_action(&wallet.window, "win.refresh", None).unwrap();
    wallet.ready().await;
    let pane = wallet.visible_inspector().await;
    assert!(Wallet::icon(&pane, "Edit label").is_sensitive());
    assert!(Wallet::icon(&pane, "Remove tag utilities").is_sensitive());
    assert!(wallet.tag_writes().is_empty());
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

// Unlocking Reserve should remove only its manual lock and leave its tag lock in force.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn removing_a_manual_coin_lock_keeps_the_tag_lock_visible() {
    let wallet = Wallet::open("win.coins").await;
    wallet.select_coin(1);
    let pane = wallet.inspector().await;
    assert!(widgets::<gtk::Switch>(&pane)[0].is_active());
    wallet
        .lock_confirmation(&pane, "Unlock coin")
        .await
        .emit_clicked();
    wallet.ready().await;
    assert_eq!(wallet.detail_name().await, "Reserve");
    let lock = &widgets::<gtk::Switch>(&wallet.window)[0];
    assert!(!lock.is_active());
    assert!(lock.is_sensitive());
    let panel = lock.ancestor(gtk::ScrolledWindow::static_type()).unwrap();
    assert!(labels(&panel).iter().any(|s| s == "Locked by tag"));
    assert_eq!(
        wallet
            .calls()
            .lines()
            .filter(|line| line.contains("lockcoin "))
            .collect::<Vec<_>>(),
        [
            "unlockcoin --in-wallet bc560f95 --in-portfolio 2 --network=btc --json -- 0000000000000000000000000000000000000000000000000000000000000004:0"
        ]
    );
    assert!(
        !labels(&wallet.window)
            .iter()
            .any(|s| s.contains("Could not confirm"))
    );
}

// A tagged coin should have its address tags above one manual lock and no footer action.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn the_manual_lock_follows_the_coins_address_tags() {
    let wallet = Wallet::open("win.coins").await;
    wallet.select_coin(1);
    let pane = wallet.inspector().await;
    let sections = widgets::<gtk::Box>(&pane);
    let header = sections
        .iter()
        .find(|b| b.has_css_class("ledger-inspector-hero"))
        .unwrap();
    let tags = header.next_sibling().unwrap();
    assert!(tags.has_css_class("inspector-tags"));
    assert_eq!(labels(&tags), ["Address tags", "reserve"]);
    let controls = tags.next_sibling().unwrap();
    assert!(labels(&controls).iter().any(|s| s == "Manual lock"));
    assert_eq!(widgets::<gtk::Switch>(&controls).len(), 1);
    assert_eq!(widgets::<gtk::Switch>(&pane).len(), 1);
    assert!(
        !sections
            .iter()
            .any(|b| b.has_css_class("inspector-actions") && b.is_mapped())
    );
}

// Cancelling a proposed manual lock must leave the original coin unlocked without a write.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn cancelling_a_coin_lock_keeps_the_coin_spendable() {
    let wallet = Wallet::open("win.coins").await;
    let pane = wallet.inspector().await;
    let confirm = wallet.lock_confirmation(&pane, "Lock coin").await;
    Wallet::icon(&pane, "Cancel").emit_clicked();
    wait_for(|| !confirm.is_mapped()).await;
    assert!(!widgets::<gtk::Switch>(&pane)[0].is_active());
    assert!(labels(&pane).iter().any(|s| s == "Spendable"));
    assert!(!wallet.calls().contains("lockcoin "));
}

// Neither a pending payment nor token protection can be removed with a manual switch.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn payment_and_token_holds_have_no_manual_lock_switch() {
    use hw_client::CoinLock;
    init();
    let mut held = support::coin_rows().remove(2);
    for reason in [
        CoinLock::Transaction,
        CoinLock::Replacement,
        CoinLock::Tokens,
    ] {
        held.lock = Some(reason);
        if reason == CoinLock::Tokens {
            held.locked_by = None;
        }
        let (page, _) = coins::view(
            &funded_network(),
            Unit::Sat,
            vec![held.clone()].into(),
            Filter::All,
            Default::default(),
            None,
        );
        assert!(widgets::<gtk::Switch>(&page).is_empty(), "{reason:?}");
    }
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

// Enter should save once for the displayed address, then refresh even if the reply is lost.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn an_inline_label_saves_once_and_refreshes_after_an_uncertain_reply() {
    let wallet = Wallet::open("win.addresses").await;
    let pane = wallet.inspector().await;
    Wallet::icon(&pane, "Edit label").emit_clicked();
    assert!(wallet.window.visible_dialog().is_none());
    let entry = &widgets::<gtk::Entry>(&pane)[0];
    wait_for(|| entry.is_mapped()).await;
    assert_eq!(entry.text(), "Invoice 17");
    entry.set_text("Spring invoice");
    entry.emit_activate();
    entry.emit_activate();
    wallet.ready().await;
    assert_eq!(wallet.calls().matches("label --in-wallet bc560f95 --in-portfolio 2 --network=btc --json -- bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc Spring invoice\n").count(), 1);
    assert_eq!(wallet.calls().matches("label ").count(), 1);
    assert!(labels(&wallet.window).iter().any(|s| s == "Spring invoice"));
    assert!(
        labels(&wallet.window)
            .iter()
            .any(|s| s.contains("Could not confirm the change"))
    );
}

// One click on an ordinary tag should submit once and show any refusal after refresh.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn an_ordinary_address_tag_needs_no_confirmation() {
    let wallet = Wallet::open("win.addresses").await;
    let pane = wallet.inspector().await;
    let remove = Wallet::icon(&pane, "Remove tag sales");
    assert!(
        !widgets::<gtk::Image>(&remove.parent().unwrap())
            .iter()
            .any(|i| {
                i.icon_name().as_deref() == Some("changes-prevent-symbolic") && i.is_visible()
            })
    );
    remove.emit_clicked();
    wait_for(|| wallet.calls().contains("untag ")).await;
    wallet.ready().await;
    assert!(wallet.window.visible_dialog().is_none());
    assert_eq!(wallet.calls().matches("untag ").count(), 1);
    assert!(
        labels(&wallet.window)
            .iter()
            .any(|s| s.contains("Cannot remove <sales>."))
    );
}

// A locking address tag should show its lock and wait for confirmation before writing.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn a_locking_address_tag_requires_confirmation_in_the_panel() {
    let wallet = Wallet::open("win.addresses").await;
    wallet.lock_sales();
    WidgetExt::activate_action(&wallet.window, "win.refresh", None).unwrap();
    wallet.ready().await;
    let pane = wallet.inspector().await;
    let chip = Wallet::icon(&pane, "Remove tag sales").parent().unwrap();
    let lock = widgets::<gtk::Image>(&chip)
        .into_iter()
        .find(|i| i.icon_name().as_deref() == Some("changes-prevent-symbolic"))
        .unwrap();
    assert!(lock.is_mapped());
    assert_eq!(lock.tooltip_text().as_deref(), Some("Locks coins"));
    let button = wallet.removal_confirmation(&pane).await;
    button.emit_clicked();
    wallet.ready().await;
    assert_eq!(wallet.calls().matches("untag ").count(), 1);
    assert!(
        labels(&wallet.window)
            .iter()
            .any(|s| s.contains("Cannot remove <sales>."))
    );
}

// A tag locked by another command after opening Details should still need confirmation.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn locking_an_address_tag_while_viewing_it_prevents_immediate_removal() {
    let wallet = Wallet::open("win.addresses").await;
    let pane = wallet.inspector().await;
    wallet.lock_sales();
    wallet.removal_confirmation(&pane).await;
}

// Neither a missing tag nor an unreadable directory proves that removing the tag is safe.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn an_unknown_address_tag_lock_requires_confirmation() {
    for reply in [r#"{"type":"tags","tags":[]}"#, ""] {
        let wallet = Wallet::open("win.addresses").await;
        wallet.set_tags(reply);
        WidgetExt::activate_action(&wallet.window, "win.refresh", None).unwrap();
        wallet.ready().await;
        let pane = wallet.inspector().await;
        wallet.removal_confirmation(&pane).await;
    }
}

// In a short window opening Add tag should reveal the search field and the suggested tag.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn address_tag_suggestions_fit_in_a_short_inspector() {
    let wallet = Wallet::open("win.addresses").await;
    wallet.window.set_default_size(640, 480);
    wait_for(|| wallet.window.height() <= 480).await;
    let pane = wallet.inspector().await;
    let scroll = &widgets::<gtk::ScrolledWindow>(&pane)[0];
    let add = Wallet::icon(&pane, "Add tag");
    wait_for(|| add.height() > 0).await;
    let button = add.compute_bounds(scroll).unwrap();
    assert!(button.y() + button.height() <= scroll.height() as f32);
    add.emit_clicked();
    let list = &widgets::<gtk::ListView>(&pane)[0];
    wait_for(|| {
        let choices = list.compute_bounds(scroll).unwrap();
        list.model().unwrap().n_items() == 1
            && choices.height() > 0.
            && choices.y() + choices.height() <= scroll.height() as f32
    })
    .await;
    let entry = widgets::<gtk::Entry>(&pane)[0]
        .compute_bounds(scroll)
        .unwrap();
    assert!(entry.y() >= 0.);
}

// A single click on a suggestion should refresh the open narrow panel with the new tag.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn adding_an_address_tag_keeps_the_updated_details_open() {
    let wallet = Wallet::open("win.addresses").await;
    let pane = wallet.inspector().await;
    Wallet::icon(&pane, "Add tag").emit_clicked();
    let list = &widgets::<gtk::ListView>(&pane)[0];
    wait_for(|| list.is_mapped() && list.model().unwrap().n_items() == 1).await;
    list.emit_by_name::<()>("activate", &[&0u32]);
    wallet.ready().await;
    assert_eq!(wallet.calls().matches("tag --in-wallet bc560f95 --in-portfolio 2 --network=btc --json -- bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc utilities\n").count(), 1);
    let chip = Wallet::icon(&wallet.window, "Remove tag utilities");
    wait_for(|| chip.is_mapped()).await;
    assert!(wallet.window.visible_dialog().is_none());
    assert!(
        !labels(&wallet.window)
            .iter()
            .any(|s| s.contains("Could not confirm"))
    );
}
