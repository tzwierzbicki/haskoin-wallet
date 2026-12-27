use super::{Kind, Query, search_text};
use crate::screens::ledger::{Unit, view};
use crate::test_support::{labels, ledger_rows, network, support, widgets};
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
    };
    assert!(!query.matches(tx, &search));
    query.tag = Some("repairs".into());
    assert!(query.matches(tx, &search));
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
