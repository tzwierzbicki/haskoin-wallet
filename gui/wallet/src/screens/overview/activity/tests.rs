use super::*;
use crate::{
    state::activity::Link,
    test_support::{init, labels, ledger_rows, support, widgets},
};

#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_bitcoin_cash_receipt_opens_its_own_network_and_shows_the_amount_in_bch() {
    let rows = ledger_rows();
    let entry = Entry {
        network: "bch".into(),
        tx: rows[3].clone(),
    };
    let fold = crate::screens::overview::breakpoint();
    let button = rows::recent(&entry, Unit::Coin, &fold);
    // 50,000 sat is 0.00050000 BCH.
    assert!(labels(&button).ends_with(&["+0.00050000".into(), "bch".into()]));
    assert_eq!(button.action_name().as_deref(), Some("win.activity"));
    let target = button.action_target_value().unwrap().get::<Link>().unwrap();
    assert_eq!(target.network, "bch");
    assert_eq!(target.resolve(&rows).unwrap().position, 3);
}

// The tooltip should mark a coloured tag and keep the payment label literal.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_recent_payment_tooltip_shows_tag_colours_and_literal_payment_text() {
    let mut tx = ledger_rows()[1].clone();
    tx.label = "Parts <R&D>".into();
    let entry = Entry {
        network: "btc".into(),
        tx,
    };
    let fold = crate::screens::overview::breakpoint();
    let button = rows::recent(&entry, Unit::Sat, &fold);
    let tip = button.tooltip_text().unwrap();
    assert!(tip.starts_with("Parts <R&D> · "));
    assert!(tip.ends_with("\nTags: repairs, ● vendor"));
    assert!(button.tooltip_markup().unwrap().contains("#07a8bd"));
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_conflicted_draft_links_to_details_without_offering_to_send_or_sign() {
    let rows = ledger_rows();
    let entry = Entry {
        network: "btc".into(),
        tx: rows[0].clone(),
    };
    let button = rows::pending(&entry, Unit::Sat);
    assert_eq!(
        labels(&button),
        ["Draft replacement", "BTC  ·  Conflicted", "−41 000 sat"]
    );
    assert_eq!(button.action_name().as_deref(), Some("win.activity"));
    let target = button.action_target_value().unwrap().get::<Link>().unwrap();
    assert_eq!(target.resolve(&rows).unwrap().position, 0);
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn an_empty_preview_has_no_attention_panel_or_links() {
    init();
    let fake = support::ledger(support::HISTORY, support::PENDING);
    let fold = crate::screens::overview::breakpoint();
    let area = view(
        &Activity::default(),
        Unit::Sat,
        &fold,
        &Attention::load(fake.directory.clone()),
    );
    assert!(widgets::<gtk::Button>(&area).is_empty());
    assert_eq!(
        labels(&area),
        ["Recent transactions", "No transactions in this preview"]
    );
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn hiding_untagged_reminders_keeps_the_receipt_and_reopening_restores_the_filter_link() {
    let rows = ledger_rows();
    let activity = Activity {
        recent: vec![Entry {
            network: "btc".into(),
            tx: rows[3].clone(),
        }],
        pending: vec![],
    };
    let fake = support::ledger(support::HISTORY, support::PENDING);
    let attention = Attention::load(fake.directory.clone());
    let fold = crate::screens::overview::breakpoint();
    let area = view(&activity, Unit::Sat, &fold, &attention);
    let window = adw::Window::builder().content(&area).build();
    window.present();
    let toggle = &widgets::<gtk::ToggleButton>(&area)[0];
    let links: Vec<_> = widgets::<gtk::Button>(&area)
        .into_iter()
        .filter(|b| b.action_name().as_deref() == Some("win.activity"))
        .collect();
    assert_eq!(links.len(), 2);
    assert!(links[1].is_mapped());
    toggle.emit_clicked();
    assert!(!links[1].is_mapped());
    assert!(links[0].is_mapped());
    assert!(toggle.is_mapped());
    toggle.emit_clicked();
    assert!(links[1].is_mapped());
    let target = links[1]
        .action_target_value()
        .unwrap()
        .get::<Link>()
        .unwrap();
    assert!(target.resolve(&rows).unwrap().untagged);
    window.close();
}

#[test]
fn a_read_only_state_location_keeps_the_choice_for_the_session() {
    let fake = support::ledger(support::HISTORY, support::PENDING);
    // A file in place of a directory also fails for a privileged test process.
    let attention = Attention::load(fake.directory.join("hw fixture"));
    attention.save(false);
    assert!(!attention.expanded.get());
}

// A new window should restore the last choice even if it now has only pending items.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_collapsed_panel_stays_collapsed_across_restarts_until_reopened() {
    let rows = ledger_rows();
    let activity = Activity {
        recent: vec![],
        pending: vec![Entry {
            network: "btc".into(),
            tx: rows[0].clone(),
        }],
    };
    let fake = support::ledger(support::HISTORY, support::PENDING);
    for expanded in [true, false, true] {
        let attention = Attention::load(fake.directory.join("state"));
        let area = view(
            &activity,
            Unit::Sat,
            &crate::screens::overview::breakpoint(),
            &attention,
        );
        let toggle = &widgets::<gtk::ToggleButton>(&area)[0];
        assert_eq!(toggle.is_active(), expanded);
        toggle.emit_clicked();
    }
}
