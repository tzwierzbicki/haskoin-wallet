use std::{cell::RefCell, rc::Rc};

use super::*;
use crate::test_support::{init, labels, scan_question, widgets};

// A repeated step starts again at zero rather than retaining its previous total.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn repeating_a_step_replaces_its_counts_without_showing_whole_sync_completion() {
    init();
    let mut view = ProgressView::new();
    for step in [
        SyncStep::ReadingBalances { done: 3, total: 3 },
        SyncStep::ReadingBalances { done: 0, total: 2 },
    ] {
        view.update(Progress {
            network: "btc".into(),
            scope: Some(PortfolioRef {
                wallet: 0,
                portfolio: 0,
            }),
            step,
        });
    }
    let text = labels(&view.widget);
    assert!(text.iter().any(|s| s == "Sync in progress"));
    assert!(text.iter().any(|s| s == "0 of 2 addresses"));
    assert!(!text.iter().any(|s| s == "3 of 3 addresses"));
    assert_eq!(
        text.iter()
            .filter(|s| s.as_str() == "Reading balances")
            .count(),
        1
    );
    assert!(!text.iter().any(|s| s.contains('%') || s == "Synced"));
}

// Work on one portfolio must not overwrite another portfolio or another network.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn latest_steps_stay_distinct_by_wallet_portfolio_and_network() {
    init();
    let mut view = ProgressView::new();
    for (network, wallet, portfolio, found) in [
        ("btc", 0, 0, 1),
        ("btc", 1, 0, 2),
        ("bch", 0, 0, 3),
        ("btc", 0, 1, 4),
    ] {
        view.update(Progress {
            network: network.into(),
            scope: Some(PortfolioRef { wallet, portfolio }),
            step: SyncStep::LookingForAddresses { found },
        });
    }
    let text = labels(&view.widget);
    for expected in [
        "Bitcoin  ·  wallet0  ·  portfolio0",
        "Bitcoin  ·  wallet1  ·  portfolio0",
        "Bitcoin Cash  ·  wallet0  ·  portfolio0",
        "Bitcoin  ·  wallet0  ·  portfolio1",
        "1 found",
        "2 found",
        "3 found",
        "4 found",
    ] {
        assert!(text.iter().any(|s| s == expected), "Missing {expected}");
    }
    assert_eq!(view.rows.len(), 4);
}

// Server health is a preliminary step and never proves a portfolio synced.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn portfolio_work_replaces_its_network_health_row_without_claiming_success() {
    init();
    let mut view = ProgressView::new();
    view.update(Progress {
        network: "btc".into(),
        scope: None,
        step: SyncStep::CheckingHealth,
    });
    assert!(
        labels(&view.widget)
            .iter()
            .any(|s| s == "Checking server health")
    );
    view.update(Progress {
        network: "btc".into(),
        scope: Some(PortfolioRef {
            wallet: 0,
            portfolio: 0,
        }),
        step: SyncStep::CheckingStore,
    });
    let text = labels(&view.widget);
    assert!(
        !text
            .iter()
            .any(|s| s == "Checking server health" || s == "Synced")
    );
    assert!(text.iter().any(|s| s == "Checking the chain"));
    assert_eq!(view.rows.len(), 1);
}

// A step without a count must clear the count of the previous step.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn an_indeterminate_step_clears_the_previous_count() {
    init();
    let mut view = ProgressView::new();
    for step in [
        SyncStep::ReadingCoins { done: 4, total: 4 },
        SyncStep::SendingAgain,
    ] {
        view.update(Progress {
            network: "btc".into(),
            scope: Some(PortfolioRef {
                wallet: 0,
                portfolio: 0,
            }),
            step,
        });
    }
    assert!(
        labels(&view.widget)
            .iter()
            .any(|s| s == "Sending a payment again")
    );
    assert_eq!(view.rows[0].count.text(), "");
    assert!(!view.rows[0].count.is_visible());
}

// The authoritative question count and all consent context must stay visible.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn the_scan_question_shows_discovered_context_and_account_chain() {
    init();
    let mut view = ProgressView::new();
    view.update(Progress {
        network: "btc".into(),
        scope: Some(PortfolioRef {
            wallet: 0,
            portfolio: 0,
        }),
        step: SyncStep::LookingForAddresses { found: 960 },
    });
    view.ask(&scan_question(), |_| {});
    let text = labels(&view.widget);
    for expected in [
        "Addresses discovered · 1000",
        "1000 found",
        "bip44 /44'/0'/0'  ·  Receiving chain",
        "The store reports used addresses as far as 1000 on the receiving chain of the bip44 account of portfolio0 on btc, and more beyond.",
        "A store that lies can report this without end.",
        "If the report is right for this wallet, answer yes. A no stops here, and nothing of what was found is kept.",
        "Keep looking?",
    ] {
        assert!(text.iter().any(|s| s == expected), "Missing {expected}");
    }
    assert!(!text.iter().any(|s| s == "960 found"));
}

// Notices and question text are shown literally, including markup and line breaks.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn wallet_text_stays_plain_and_complete() {
    init();
    let mut view = ProgressView::new();
    view.notice("<b>Notice & details</b>\nSecond line");
    let mut question = scan_question();
    question.context = vec!["<i>Context & details</i>\nSecond line".into()];
    question.question = "<b>Keep looking?</b>".into();
    view.ask(&question, |_| {});
    let text = labels(&view.widget);
    for expected in [
        "<b>Notice & details</b>\nSecond line",
        "<i>Context & details</i>\nSecond line",
        "<b>Keep looking?</b>",
    ] {
        assert!(text.iter().any(|s| s == expected));
    }
    assert!(
        widgets::<gtk::Label>(&view.widget)
            .iter()
            .all(|label| !label.uses_markup())
    );
}

// One answer disables both choices and later clicks cannot send another reply.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn one_click_sends_only_one_explicit_answer() {
    init();
    let mut view = ProgressView::new();
    let answers = Rc::new(RefCell::new(Vec::new()));
    let sent = answers.clone();
    view.ask(&scan_question(), move |answer| {
        sent.borrow_mut().push(answer)
    });
    let buttons = widgets::<gtk::Button>(&view.widget);
    assert_eq!(buttons.len(), 2);
    assert_eq!(buttons[0].label().as_deref(), Some("No"));
    assert_eq!(buttons[1].label().as_deref(), Some("Yes"));
    assert!(buttons.iter().all(|button| !button.receives_default()));
    buttons[1].emit_clicked();
    buttons[0].emit_clicked();
    buttons[1].emit_clicked();
    assert_eq!(*answers.borrow(), [true]);
    assert!(buttons.iter().all(|button| !button.is_sensitive()));
    view.answered();
    assert!(widgets::<gtk::Button>(&view.widget).is_empty());
}

// Replacing a question invalidates every button from the earlier question.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_second_question_replaces_the_first_and_has_its_own_single_answer() {
    init();
    let mut view = ProgressView::new();
    let answers = Rc::new(RefCell::new(Vec::new()));
    let first = answers.clone();
    view.ask(&scan_question(), move |answer| {
        first.borrow_mut().push((1, answer))
    });
    let old_buttons = widgets::<gtk::Button>(&view.widget);
    let mut question = scan_question();
    question.id = 2;
    question.discovered = 2000;
    question.internal = true;
    question.context = vec!["The store reports more used change addresses.".into()];
    let second = answers.clone();
    view.ask(&question, move |answer| {
        second.borrow_mut().push((2, answer))
    });
    old_buttons[1].emit_clicked();
    let buttons = widgets::<gtk::Button>(&view.widget);
    buttons[0].emit_clicked();
    assert_eq!(*answers.borrow(), [(2, false)]);
    let text = labels(&view.widget);
    assert!(text.iter().any(|s| s == "Addresses discovered · 2000"));
    assert!(
        text.iter()
            .any(|s| s == "bip44 /44'/0'/0'  ·  Change chain")
    );
    assert!(!text.iter().any(|s| s == "Addresses discovered · 1000"));
}

// Stopping removes consent and prevents queued or detached controls from answering.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn stopping_removes_the_question_and_invalidates_its_buttons() {
    init();
    let mut view = ProgressView::new();
    let answers = Rc::new(RefCell::new(Vec::new()));
    let sent = answers.clone();
    view.ask(&scan_question(), move |answer| {
        sent.borrow_mut().push(answer)
    });
    let buttons = widgets::<gtk::Button>(&view.widget);
    view.stopping();
    buttons[0].emit_clicked();
    buttons[1].emit_clicked();
    view.ask(&scan_question(), |_| {
        panic!("A stopped sync cannot ask again")
    });
    assert!(answers.borrow().is_empty());
    assert!(widgets::<gtk::Button>(&view.widget).is_empty());
    assert!(labels(&view.widget).iter().any(|s| s == "Stopping sync…"));
    assert!(!view.spinner.is_spinning());
}

// Enter cannot choose an answer until the user moves focus to an answer button.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_question_focuses_content_and_has_no_default_answer() {
    init();
    let mut view = ProgressView::new();
    let window = gtk::Window::new();
    window.set_child(Some(&view.widget));
    let answers = Rc::new(RefCell::new(Vec::new()));
    let sent = answers.clone();
    view.ask(&scan_question(), move |answer| {
        sent.borrow_mut().push(answer)
    });
    assert_eq!(
        gtk::prelude::GtkWindowExt::focus(&window),
        Some(view.widget.clone().upcast())
    );
    assert!(window.default_widget().is_none());
    assert!(answers.borrow().is_empty());
    window.destroy();
}

// Removing a question must release its buttons and their Rust callbacks.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn answered_questions_release_their_buttons_and_callbacks() {
    init();
    let mut view = ProgressView::new();
    let callback = Rc::new(());
    let weak_callback = Rc::downgrade(&callback);
    view.ask(&scan_question(), move |_| {
        let _ = &callback;
    });
    let buttons = widgets::<gtk::Button>(&view.widget);
    let weak_button = buttons[0].downgrade();
    drop(buttons);
    view.answered();
    assert!(weak_button.upgrade().is_none());
    assert!(weak_callback.upgrade().is_none());
}

// Long scan context must fit a narrow pane by wrapping instead of adding horizontal scroll.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn long_question_context_keeps_the_progress_view_narrow() {
    init();
    let mut view = ProgressView::new();
    let mut question = scan_question();
    question.context = vec!["The server reports more used addresses. ".repeat(100)];
    view.ask(&question, |_| {});
    let (minimum, _, _, _) = view.widget.measure(gtk::Orientation::Horizontal, -1);
    assert!(minimum <= 320, "Minimum width was {minimum}");
    assert_eq!(view.widget.hscrollbar_policy(), gtk::PolicyType::Never);
}
