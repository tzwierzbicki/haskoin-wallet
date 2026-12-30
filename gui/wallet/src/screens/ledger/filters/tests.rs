use super::{Controls, Kind, Query, matches_directory, search_text};
use crate::screens::ledger::{Unit, view, view_filtered};
use crate::state::directory::Match;
use crate::test_support::{init, labels, ledger_rows, network, support, sync::wait_for, widgets};
use adw::prelude::*;

#[test]
fn a_contact_tag_sorts_a_payment_even_without_transaction_tags() {
    let mut rows = support::ledger_rows();
    let tx = &mut rows[1];
    tx.tags.clear();
    let query = Query {
        kind: Kind::Untagged,
        words: vec![],
        tag: None,
        directory: None,
    };
    assert!(!query.matches(tx, ""));
}

#[test]
fn a_tag_on_our_address_does_not_sort_the_payment() {
    let mut rows = support::ledger_rows();
    let tx = &mut rows[1];
    tx.tags.clear();
    tx.contacts.clear();
    let query = Query {
        kind: Kind::Untagged,
        words: vec![],
        tag: None,
        directory: None,
    };
    assert!(query.matches(tx, ""));
}

#[test]
fn a_tag_filter_matches_a_whole_name_while_search_matches_fragments() {
    let rows = support::ledger_rows();
    let tx = &rows[1];
    let search = search_text(tx);
    let mut query = Query {
        kind: Kind::Outgoing,
        words: vec!["vend".into()],
        tag: Some("repair".into()),
        directory: None,
    };
    assert!(!query.matches(tx, &search));
    query.tag = Some("repairs".into());
    assert!(query.matches(tx, &search));
}

#[test]
fn a_contact_filter_matches_the_full_address_in_inputs_outputs_or_contacts() {
    let mut rows = support::ledger_rows();
    let tx = &mut rows[1];
    // The contact entry still identifies the address without an output entry.
    tx.other_outputs
        .remove("1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU");
    for address in [
        "1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj",
        "17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn",
        "1BoatSLRHtKNngkdXEeobR76b53LETtpyT",
        "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo",
        "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU",
    ] {
        assert!(
            matches_directory(tx, &Match::Contact(address.into())),
            "{address}"
        );
    }
    for fragment in ["1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSS", "Repair Workshop"] {
        assert!(
            !matches_directory(tx, &Match::Contact(fragment.into())),
            "{fragment}"
        );
    }
}

#[test]
fn a_contact_paid_alongside_us_is_not_a_party_to_our_receipt() {
    let mut rows = support::ledger_rows();
    let receipt = &mut rows[3];
    let address = "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo";
    receipt.other_outputs.insert(address.into(), 25000);
    assert!(!matches_directory(receipt, &Match::Contact(address.into())));
}

#[test]
fn a_directory_tag_matches_a_whole_name_across_all_tag_sources() {
    let rows = support::ledger_rows();
    let tx = &rows[1];
    for name in ["repairs", "vendor", "reserve"] {
        assert!(
            matches_directory(tx, &Match::Tag(name.into(), None)),
            "{name}"
        );
    }
    for fragment in ["repair", "vend", "reserv"] {
        assert!(
            !matches_directory(tx, &Match::Tag(fragment.into(), None)),
            "{fragment}"
        );
    }
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_contact_link_keeps_its_address_filter_and_selection_as_the_unit_changes() {
    let rows = ledger_rows();
    let contact = Match::Contact("1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU".into());
    let (_page, register) = view_filtered(
        &network(),
        Unit::Coin,
        rows.clone(),
        None,
        Some(&contact),
        Default::default(),
    );
    assert_eq!(register.sheet.selection.n_items(), 3);
    register.sheet.selection.set_selected(1);

    let (_page, next) = view(&network(), Unit::Sat, rows, Some(register));
    assert_eq!(next.sheet.selection.n_items(), 3);
    assert!(next.filters.directory_label.is_visible());
    assert_eq!(
        next.filters.directory_label.text(),
        "Contact address · 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU"
    );
    assert_eq!(
        next.selected().and_then(|tx| tx.txid.as_deref()),
        Some("a94ab55b668b0e2b42edd7d2dcead11137f4b8431d6816245da1b004f83836b1")
    );
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_directory_tag_stays_active_without_matches_until_clear() {
    let rows = ledger_rows();
    let tag = Match::Tag("reserve".into(), None);
    let (_page, register) = view_filtered(
        &network(),
        Unit::Sat,
        rows.clone(),
        None,
        Some(&tag),
        Default::default(),
    );
    assert_eq!(register.sheet.selection.n_items(), 3);

    let (_page, next) = view(
        &network(),
        Unit::Sat,
        vec![rows[3].clone()].into(),
        Some(register),
    );
    assert_eq!(next.sheet.selection.n_items(), 0);
    assert!(next.filters.directory_label.is_visible());
    assert_eq!(
        next.filters.directory_label.text(),
        "Transaction, contact or wallet address tag · ● reserve"
    );
    assert!(next.filters.directory_label.label().contains("#4784da"));
    assert!(next.filters.clear.is_sensitive());
    next.filters.clear.emit_clicked();
    assert_eq!(next.sheet.selection.n_items(), 1);
    assert!(!next.filters.directory_label.is_visible());
}

// A scope with no matching history should show the colour sent by the directory.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn an_empty_ledger_scope_uses_the_tag_colour_from_the_directory() {
    init();
    let tag = Match::Tag("reserve".into(), Some("blue".into()));
    let controls = Controls::new(&[], None, Some(&tag));
    assert_eq!(
        controls.directory_label.text(),
        "Transaction, contact or wallet address tag · ● reserve"
    );
    assert!(controls.directory_label.label().contains("#4784da"));
}

// A selected tag should show its colour while the filter uses the tag name.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn a_selected_contact_tag_displays_its_colour_and_keeps_its_name() {
    let rows = ledger_rows();
    let controls = Controls::new(&rows, None, None);
    let window = adw::Window::builder().content(&controls.tags).build();
    controls.tags.set_selected(2);
    window.present();
    let marker = r##"<span foreground="#07a8bd">●</span> vendor"##;
    wait_for(|| {
        widgets::<gtk::Label>(&controls.tags)
            .iter()
            .any(|label| label.is_mapped() && label.label() == marker)
    })
    .await;
    assert_eq!(controls.selected_tag().as_deref(), Some("vendor"));
    window.close();
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn pending_shows_only_pending_amounts_and_clear_restores_both_sets() {
    let (page, register) = view(&network(), Unit::Sat, ledger_rows(), None);
    let footer = widgets::<gtk::Grid>(&page)
        .into_iter()
        .find(|grid| grid.has_css_class("ledger-totals"))
        .unwrap();
    register.filters.kinds.set_active_name(Some("Pending"));
    assert_eq!(register.sheet.selection.n_items(), 1);
    assert_eq!(
        labels(&footer),
        [
            "1 of 4 transactions",
            "Outgoing",
            "Incoming",
            "Posted · 0",
            "0 sat",
            "0 sat",
            "Pending · 1",
            "41 000 sat",
            "0 sat",
        ]
    );
    register.filters.clear.emit_clicked();
    assert_eq!(
        labels(&footer),
        [
            "4 transactions · 1 excluded from totals",
            "Outgoing",
            "Incoming",
            "Posted · 2",
            "41 000 sat",
            "50 000 sat",
            "Pending · 1",
            "41 000 sat",
            "0 sat",
        ]
    );
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn changing_units_preserves_the_filtered_selection_and_its_full_history_balance() {
    let rows = ledger_rows();
    let (_page, register) = view(&network(), Unit::Coin, rows.clone(), None);
    register.sheet.selection.set_selected(1);
    register.filters.search.set_text("VENDOR payment");
    register.filters.kinds.set_active_name(Some("Outgoing"));
    register.filters.tags.set_selected(1);
    assert_eq!(register.sheet.selection.n_items(), 2);
    assert_eq!(
        register.selected().and_then(|tx| tx.txid.as_deref()),
        Some("a94ab55b668b0e2b42edd7d2dcead11137f4b8431d6816245da1b004f83836b1")
    );
    let (_next, next) = view(&network(), Unit::Sat, rows, Some(register));
    assert_eq!(
        next.filters.kinds.active_name().as_deref(),
        Some("Outgoing")
    );
    assert_eq!(next.filters.selected_tag().as_deref(), Some("repairs"));
    assert_eq!(next.filters.search.text(), "VENDOR payment");
    let summary = labels(&next.inspector_tabs.parent().unwrap());
    assert!(
        summary
            .windows(2)
            .any(|line| line == ["Running balance", "9 000 sat"])
    );
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn choosing_untagged_and_a_specific_tag_replaces_the_other_choice() {
    let (_page, register) = view(&network(), Unit::Sat, ledger_rows(), None);
    let controls = &register.filters;
    controls.tags.set_selected(1);
    controls.kinds.set_active_name(Some("Untagged"));
    assert_eq!(controls.selected_tag(), None);
    assert_eq!(register.sheet.selection.n_items(), 1);
    controls.tags.set_selected(2);
    assert_eq!(controls.kinds.active_name().as_deref(), Some("All"));
    assert_eq!(register.sheet.selection.n_items(), 3);
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_removed_tag_stays_selected_after_refresh_until_cleared() {
    let rows = ledger_rows();
    let (_page, register) = view(&network(), Unit::Coin, rows.clone(), None);
    register.filters.tags.set_selected(2);
    let (_page, next) = view(
        &network(),
        Unit::Coin,
        vec![rows[3].clone()].into(),
        Some(register),
    );
    assert_eq!(next.filters.selected_tag().as_deref(), Some("vendor"));
    assert_eq!(next.sheet.selection.n_items(), 0);
    assert_eq!(next.selected(), None);
    next.filters.clear.emit_clicked();
    assert_eq!(next.sheet.selection.n_items(), 1);
}

#[gtk::test]
#[ignore = "requires an isolated display"]
async fn search_can_narrow_incoming_to_no_matches_and_clear_returns_to_all() {
    let (page, register) = view(&network(), Unit::Sat, ledger_rows(), None);
    let controls = &register.filters;
    controls.kinds.set_active_name(Some("Incoming"));
    assert_eq!(register.sheet.selection.n_items(), 1);
    assert_eq!(
        register.selected().and_then(|tx| tx.txid.as_deref()),
        Some("a16ab47fec4dadea83515835516e9240df6507475dd0f0c8cd4eba835cfd080e")
    );
    controls.search.set_text("Workshop");
    gtk::glib::timeout_future(std::time::Duration::from_millis(300)).await;
    assert_eq!(register.sheet.selection.n_items(), 0);
    assert!(
        labels(&page)
            .iter()
            .any(|text| text == "0 of 4 transactions")
    );
    assert!(!register.inspector_tabs.is_sensitive());
    controls.clear.emit_clicked();
    assert_eq!(register.sheet.selection.n_items(), 4);
    assert!(controls.search.text().is_empty());
    assert!(register.inspector_tabs.is_sensitive());
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn clearing_a_search_just_after_filtering_restores_all_incoming_rows() {
    let (page, register) = view(&network(), Unit::Sat, ledger_rows(), None);
    let controls = &register.filters;
    controls.search.set_text("Workshop");
    controls.kinds.set_active_name(Some("Incoming"));
    assert_eq!(register.sheet.selection.n_items(), 0);
    controls.search.set_text("");
    controls.search.emit_activate();
    assert_eq!(register.sheet.selection.n_items(), 1);
    let strip = widgets::<adw::WrapBox>(&page)
        .into_iter()
        .find(|bar| bar.has_css_class("ledger-figures"))
        .unwrap();
    // The full balance is 50,000 received − 41,000 spent = 9,000 sat.
    assert!(
        labels(&strip)
            .windows(3)
            .any(|line| line == ["Total", "9 000", "sat"])
    );
}
