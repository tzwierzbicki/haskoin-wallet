//! Run on a private display. The copy test uses that display's clipboard.

use super::{Unit, view};
use crate::test_support::{labels, ledger_rows, network, widgets};
use adw::prelude::*;
use gtk::glib;

// Searching for the name of a receiving address should find the receipt under that heading.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn the_receipt_name_finds_the_same_transaction_in_search_and_summary() {
    let mut rows = ledger_rows().to_vec();
    let receipt = &mut rows[3];
    receipt.label.clear();
    receipt.own_outputs.values_mut().next().unwrap().label = "Studio receipts".into();
    let (_page, register) = view(&network(), Unit::Coin, rows.into(), None);
    register.filters.search.set_text("studio RECEIPTS");
    register.filters.search.emit_activate();
    assert_eq!(register.sheet.selection.n_items(), 1);
    assert_eq!(
        register.selected().and_then(|tx| tx.txid.as_deref()),
        Some("a16ab47fec4dadea83515835516e9240df6507475dd0f0c8cd4eba835cfd080e")
    );
    let pane = register.sheet.panes.sidebar().unwrap();
    let title = widgets::<gtk::Label>(&pane)
        .into_iter()
        .find(|label| label.has_css_class("ledger-inspector-description"))
        .unwrap();
    assert_eq!(title.text(), "Studio receipts");
}

// The pencil on a contact name should start blank and save only a transaction label.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn editing_a_payment_named_after_a_contact_only_labels_the_transaction() {
    use crate::test_support::{edit::Wallet, support, sync::wait_for};
    use std::{cell::RefCell, rc::Rc};

    let mut rows = ledger_rows().to_vec();
    rows[0].label.clear();
    rows[0].own_outputs.values_mut().next().unwrap().change = Some(true);
    let (page, register) = view(&network(), Unit::Coin, rows.into(), None);
    let fake = support::FakeHw::serving(&[]);
    let writes = Rc::new(RefCell::new(Vec::new()));
    register.edits.connect(fake.client(), {
        let writes = writes.clone();
        move |edit| writes.borrow_mut().push(edit)
    });
    register.edits.set_enabled(true);
    let window = adw::Window::builder()
        .content(&page)
        .default_width(1160)
        .default_height(650)
        .build();
    window.present();
    let pane = register.sheet.panes.sidebar().unwrap();
    let pencil = Wallet::icon(&pane, "Edit label");
    wait_for(|| pencil.is_mapped()).await;
    assert_eq!(labels(&pencil.parent().unwrap()), ["Repair Workshop"]);
    pencil.emit_clicked();
    let entry = &widgets::<gtk::Entry>(&pane)[0];
    assert_eq!(entry.text(), "");
    entry.set_text("Bike service");
    entry.emit_activate();
    assert_eq!(
        *writes.borrow(),
        [hw_client::Edit::Label {
            record: hw_client::Record::Transaction {
                network: "btc".into(),
                id: "0000000000000000000000000000000000000000000000000000000000000007".into(),
            },
            label: "Bike service".into(),
        }]
    );
    window.destroy();
}

// The Tags heading should explain why wallet address tags are absent from the column.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn the_tags_heading_explains_which_tags_the_register_shows() {
    let (_page, register) = view(&network(), Unit::Coin, ledger_rows(), None);
    let header = register.sheet.table.first_child().unwrap();
    let heading = widgets::<gtk::Widget>(&header)
        .into_iter()
        .find(|item| item.parent().as_ref() == Some(&header) && labels(item) == ["Tags"])
        .unwrap();
    assert_eq!(
        heading.tooltip_text().as_deref(),
        Some(
            "Tags assigned to the transaction and its contacts. Wallet address tags are shown separately in Details."
        )
    );
}

// The transaction's own tags and Add tag should share the section immediately after the summary.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn transaction_tags_have_their_own_section_below_the_status() {
    let (_page, register) = view(&network(), Unit::Coin, ledger_rows(), None);
    let pane = register.sheet.panes.sidebar().unwrap();
    let headline = widgets::<gtk::Box>(&pane)
        .into_iter()
        .find(|b| b.has_css_class("ledger-inspector-hero"))
        .unwrap();
    let tags = headline.next_sibling().unwrap();
    assert!(tags.has_css_class("inspector-section"));
    assert!(!labels(&headline).iter().any(|text| text == "repairs"));
    assert!(labels(&tags).iter().any(|text| text == "repairs"));
    assert!(
        widgets::<gtk::Button>(&tags)
            .iter()
            .any(|button| button.tooltip_text().as_deref() == Some("Add tag"))
    );
}

// Both tabs should mark the locking address tag alone, even when a contact has the same tag.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn inputs_and_outputs_mark_only_locking_address_tags() {
    use crate::{state::TagLocks, test_support::support};

    let mut rows = ledger_rows().to_vec();
    let tx = &mut rows[0];
    let vendor = tx.contacts.values().next().unwrap().tags[0].clone();
    let change = tx.address_tags.values_mut().next().unwrap();
    change.push(vendor);
    let tags = change.clone();
    tx.address_tags
        .insert("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj".into(), tags);
    let settings = support::TAGS.replace("sales", "vendor").replacen(
        "\"lockscoins\": false",
        "\"lockscoins\": true",
        1,
    );
    let fake = support::FakeHw::serving(&[("tags --json", &settings, 0)]);
    let locks = TagLocks::read(&fake.client());
    let (_page, register) =
        super::view_filtered(&network(), Unit::Coin, rows.into(), None, None, locks);
    let pane = register.sheet.panes.sidebar().unwrap();
    for tab in ["inputs", "outputs"] {
        register.inspector_tabs.set_active_name(Some(tab));
        let locked: Vec<_> = widgets::<gtk::Image>(&pane)
            .into_iter()
            .filter(|i| {
                i.icon_name().as_deref() == Some("changes-prevent-symbolic") && i.is_visible()
            })
            .flat_map(|i| labels(&i.parent().unwrap()))
            .collect();
        assert_eq!(locked, ["vendor"], "{tab}");
    }
}

// A transaction's edits should disappear on Inputs and Outputs and return once on Summary.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn transaction_edits_are_only_available_on_the_summary() {
    let (_page, register) = view(&network(), Unit::Coin, ledger_rows(), None);
    let pane = register.sheet.panes.sidebar().unwrap();
    for tab in ["inputs", "outputs", "summary"] {
        register.inspector_tabs.set_active_name(Some(tab));
        let edits: Vec<_> = widgets::<gtk::Button>(&pane)
            .into_iter()
            .filter_map(|b| b.tooltip_text())
            .filter(|text| {
                matches!(text.as_str(), "Edit label" | "Add tag") || text.starts_with("Remove tag ")
            })
            .collect();
        if tab == "summary" {
            assert_eq!(edits, ["Edit label", "Remove tag repairs", "Add tag"]);
        } else {
            assert!(edits.is_empty(), "{tab}: {edits:?}");
        }
    }
}

#[gtk::test]
#[ignore = "requires an isolated display and clipboard"]
async fn copying_a_wrapped_transaction_id_preserves_every_character() {
    let (page, register) = view(&network(), Unit::Coin, ledger_rows(), None);
    register.sheet.selection.set_selected(1);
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
    let (_page, register) = view(&network(), Unit::Coin, ledger_rows(), None);
    register.sheet.selection.set_selected(1);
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
    let (_page, register) = view(&network(), Unit::Coin, ledger_rows(), None);
    let inspector = register.inspector_tabs.parent().unwrap();
    let draft = labels(&inspector);
    assert!(draft.iter().any(|s| s == "Unsigned transaction hash"));
    assert!(!draft.iter().any(|s| s == "Transaction ID"));
    assert!(draft.iter().any(|s| s == "Conflicted"));
    register.sheet.selection.set_selected(2);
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
    let (_page, register) = view(&network(), Unit::Coin, rows.clone(), None);
    register.sheet.selection.set_selected(1);
    register.inspector_tabs.set_active_name(Some("inputs"));
    let (_next_page, next) = view(&network(), Unit::Sat, rows, Some(register));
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
    let (page, register) = view(&network(), Unit::Coin, ledger_rows(), None);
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
        register.sheet.selection.set_selected(row);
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
    let (_page, register) = view(&network(), Unit::Sat, vec![receipt].into(), None);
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
    let payment = &mut std::sync::Arc::make_mut(&mut rows)[1];
    payment
        .other_outputs
        .insert("1BoatSLRHtKNngkdXEeobR76b53LETtpyT".into(), 3000);
    payment
        .other_inputs
        .insert("1BoatSLRHtKNngkdXEeobR76b53LETtpyT".into(), 9000);
    let (_page, register) = view(&network(), Unit::Sat, rows, None);
    register.sheet.selection.set_selected(1);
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
    assert_eq!(register.sheet.selection.selected(), 1);
    assert!(labels(&inspector).iter().any(|s| s == "3 000 sat"));
}

#[gtk::test]
#[ignore = "requires an isolated display"]
async fn a_long_contact_name_wraps_without_splitting_the_payment_amount() {
    let mut rows = ledger_rows();
    let payment = &mut std::sync::Arc::make_mut(&mut rows)[1];
    let contact = payment.contacts.values_mut().next().unwrap();
    contact.label = "European Operations and Overseas Infrastructure Maintenance Services".into();
    let (page, register) = view(&network(), Unit::Coin, rows, None);
    register.sheet.selection.set_selected(1);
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

#[gtk::test]
#[ignore = "requires an isolated display"]
async fn entering_a_tag_immediately_moves_focus_to_the_matching_payment() {
    let (page, register) = view(&network(), Unit::Sat, ledger_rows(), None);
    let window = adw::Window::builder()
        .content(&page)
        .default_width(640)
        .default_height(480)
        .build();
    window.present();
    glib::timeout_future(std::time::Duration::from_millis(100)).await;
    let search = &register.filters.search;
    search.grab_focus();
    search.set_text("vendor a94ab55b");
    search.emit_activate();
    assert_eq!(register.sheet.selection.n_items(), 1);
    assert_eq!(
        register.selected().and_then(|tx| tx.txid.as_deref()),
        Some("a94ab55b668b0e2b42edd7d2dcead11137f4b8431d6816245da1b004f83836b1")
    );
    assert!(
        gtk::prelude::RootExt::focus(&window)
            .unwrap()
            .is_ancestor(&register.sheet.table)
    );
    window.close();
}

#[gtk::test]
#[ignore = "requires an isolated display"]
async fn closing_details_returns_to_the_same_payment_in_a_narrow_window() {
    let (page, register) = view(&network(), Unit::Sat, ledger_rows(), None);
    let window = adw::Window::builder()
        .content(&page)
        .default_width(640)
        .default_height(480)
        .build();
    window.present();
    glib::timeout_future(std::time::Duration::from_millis(100)).await;
    register
        .sheet
        .table
        .emit_by_name::<()>("activate", &[&1_u32]);
    glib::timeout_future(std::time::Duration::from_millis(300)).await;
    let inspector = register.sheet.panes.sidebar().unwrap();
    assert!(
        gtk::prelude::RootExt::focus(&window)
            .unwrap()
            .is_ancestor(&inspector)
    );
    let text = labels(&inspector);
    assert!(text.iter().any(|label| label == "Repair Workshop"));
    assert!(
        text.windows(2)
            .any(|line| line == ["Transaction fee", "1 000 sat"])
    );
    widgets::<gtk::Button>(&inspector)
        .into_iter()
        .find(|button| button.icon_name().as_deref() == Some("window-close-symbolic"))
        .unwrap()
        .emit_clicked();
    glib::timeout_future(std::time::Duration::from_millis(300)).await;
    assert!(!register.sheet.panes.shows_sidebar());
    assert_eq!(register.sheet.selection.selected(), 1);
    assert!(
        gtk::prelude::RootExt::focus(&window)
            .unwrap()
            .is_ancestor(&register.sheet.table)
    );
    window.close();
}

#[gtk::test]
#[ignore = "requires an isolated display"]
async fn refreshing_compact_rows_keeps_the_payment_in_view_after_newer_entries_arrive() {
    let rows = ledger_rows();
    let (page, register) = view(&network(), Unit::Coin, rows.clone(), None);
    let window = adw::Window::builder()
        .content(&page)
        .default_width(1150)
        .default_height(600)
        .build();
    window.present();
    glib::timeout_future(std::time::Duration::from_millis(100)).await;
    register.sheet.selection.set_selected(1);
    widgets::<gtk::ToggleButton>(&page)
        .into_iter()
        .find(|button| button.label().as_deref() == Some("Compact"))
        .unwrap()
        .set_active(true);

    let mut history: Vec<_> = (0..100)
        .map(|id| {
            let mut receipt = rows[3].clone();
            receipt.txid = Some(format!("{id:064x}"));
            receipt
        })
        .collect();
    history.extend_from_slice(&rows);
    let (page, next) = view(&network(), Unit::Sat, history.into(), Some(register));
    window.set_content(Some(&page));
    glib::timeout_future(std::time::Duration::from_millis(300)).await;
    assert_eq!(next.sheet.selection.selected(), 101);
    assert!(next.sheet.table.has_css_class("compact"));
    let payment = widgets::<gtk::Label>(&next.sheet.table)
        .into_iter()
        .find(|label| label.text() == "Workshop payment")
        .unwrap();
    let bounds = payment.compute_bounds(&next.sheet.table).unwrap();
    assert!(
        bounds.y() > 0. && bounds.y() + bounds.height() <= next.sheet.table.height() as f32,
        "Payment at {bounds:?} in a table of height {}",
        next.sheet.table.height()
    );
    window.close();
}

#[gtk::test]
#[ignore = "requires an isolated display"]
async fn following_a_coin_opens_the_pending_payment_even_in_a_narrow_window() {
    let (page, register) = view(&network(), Unit::Sat, ledger_rows(), None);
    register.inspect(0);
    let window = adw::Window::builder()
        .content(&page)
        .default_width(640)
        .default_height(480)
        .build();
    window.present();
    glib::timeout_future(std::time::Duration::from_millis(400)).await;
    assert!(register.sheet.panes.shows_sidebar());
    let text = labels(&register.sheet.panes.sidebar().unwrap());
    assert!(text.iter().any(|label| label == "Draft replacement"));
    window.close();
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_selected_online_payment_follows_its_transaction_id_into_history() {
    let mut before = ledger_rows().to_vec();
    let mut sent = before[1].clone();
    sent.pending = before[0].pending.clone();
    let pending = sent.pending.as_mut().unwrap();
    pending.signed = true;
    pending.online = true;
    pending.conflicted = false;
    sent.balance = None;
    before[1] = sent;
    before.remove(0);
    let (_page, old) = view(&network(), Unit::Sat, before.into(), None);

    let mut after = ledger_rows().to_vec();
    after.remove(0);
    after.reverse();
    let (_page, new) = view(&network(), Unit::Sat, after.into(), Some(old));
    assert_eq!(new.sheet.selection.selected(), 2);
    assert_eq!(
        new.selected().unwrap().txid.as_deref(),
        Some("a94ab55b668b0e2b42edd7d2dcead11137f4b8431d6816245da1b004f83836b1")
    );
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_posted_selection_stays_in_history_when_a_pending_row_has_the_same_id() {
    let rows = ledger_rows();
    let (_page, old) = view(&network(), Unit::Sat, rows.clone(), None);
    old.sheet.selection.set_selected(1);
    let mut refreshed = rows.to_vec();
    refreshed[0].txid = rows[1].txid.clone();
    refreshed[0].pending.as_mut().unwrap().signed = true;
    let (_page, new) = view(&network(), Unit::Sat, refreshed.into(), Some(old));
    assert_eq!(new.sheet.selection.selected(), 1);
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn an_untagged_overview_link_selects_its_receipt_among_untagged_rows() {
    use crate::state::activity::Entry;
    let mut rows = ledger_rows().to_vec();
    let receipt = Entry {
        network: "btc".into(),
        tx: rows[3].clone(),
    };
    // A newer untagged draft precedes the receipt. The two tagged rows
    // disappear when the link activates the Untagged filter.
    rows[0].tags.clear();
    rows[0].contacts.clear();
    let selection = receipt.link(true).resolve(&rows).unwrap();
    let (_page, register) = view(&network(), Unit::Sat, rows.into(), None);
    register.follow(&selection);
    assert_eq!(
        register.filters.kinds.active_name().as_deref(),
        Some("Untagged")
    );
    assert_eq!(register.sheet.selection.n_items(), 2);
    assert_eq!(register.sheet.selection.selected(), 1);
    assert_eq!(register.selected().unwrap().label, "Funding");
}

// Switching rows must detach a draft so Enter cannot write to either payment.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn changing_payment_discards_the_label_draft() {
    use crate::test_support::{edit::Wallet, support, sync::wait_for};
    let (page, register) = view(&network(), Unit::Coin, ledger_rows(), None);
    let fake = support::FakeHw::serving(&[]);
    register
        .edits
        .connect(fake.client(), |_| panic!("unexpected write"));
    register.edits.set_enabled(true);
    let window = adw::Window::builder()
        .content(&page)
        .default_width(1160)
        .default_height(650)
        .build();
    window.present();
    let pane = register.sheet.panes.sidebar().unwrap();
    let pencil = Wallet::icon(&pane, "Edit label");
    wait_for(|| pencil.is_mapped()).await;
    pencil.emit_clicked();
    let entry = &widgets::<gtk::Entry>(&pane)[0];
    entry.set_text("Unsaved");
    assert!(register.edits.cancel());
    assert!(register.sheet.panes.shows_sidebar());
    pencil.emit_clicked();
    let entry = &widgets::<gtk::Entry>(&pane)[0];
    assert_eq!(entry.text(), "Draft replacement");
    entry.set_text("Unsaved");
    register.sheet.selection.set_selected(1);
    entry.emit_activate();
    assert!(widgets::<gtk::Entry>(&pane).is_empty());
    assert!(labels(&pane).iter().any(|s| s == "Workshop payment"));
    window.destroy();
}

// A tag on the recipient can be applied to the pending payment by its unsigned hash.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn choosing_a_contact_tag_applies_it_to_the_pending_payment() {
    use crate::test_support::{edit::Wallet, support, sync::wait_for};
    use std::{cell::RefCell, rc::Rc};
    let (page, register) = view(&network(), Unit::Coin, ledger_rows(), None);
    let directory = support::TAGS
        .replace("sales", "repairs")
        .replace("utilities", "vendor");
    let fake = support::FakeHw::serving(&[("tags --json", &directory, 0)]);
    let writes = Rc::new(RefCell::new(Vec::new()));
    register.edits.connect(fake.client(), {
        let writes = writes.clone();
        move |edit| writes.borrow_mut().push(edit)
    });
    register.edits.set_enabled(true);
    let window = adw::Window::builder()
        .content(&page)
        .default_width(1160)
        .default_height(650)
        .build();
    window.present();
    let pane = register.sheet.panes.sidebar().unwrap();
    let add = Wallet::icon(&pane, "Add tag");
    wait_for(|| add.is_mapped()).await;
    add.emit_clicked();
    let list = &widgets::<gtk::ListView>(&pane)[0];
    wait_for(|| list.is_mapped() && list.model().unwrap().n_items() == 1).await;
    assert!(widgets::<gtk::MenuButton>(&pane).is_empty());
    list.emit_by_name::<()>("activate", &[&0u32]);
    assert_eq!(
        *writes.borrow(),
        [hw_client::Edit::Tag {
            record: hw_client::Record::Transaction {
                network: "btc".into(),
                id: "0000000000000000000000000000000000000000000000000000000000000007".into(),
            },
            tag: "vendor".into(),
            add: true,
        }]
    );
    window.destroy();
}

// Related tags should lead to their exact records and never offer a transaction removal.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn contact_and_address_tags_link_to_their_owners_below_the_transaction_tags() {
    let (_page, register) = view(&network(), Unit::Coin, ledger_rows(), None);
    let pane = register.sheet.panes.sidebar().unwrap();
    let strip = widgets::<gtk::Box>(&pane)
        .into_iter()
        .find(|b| b.has_css_class("inspector-tags"))
        .unwrap();
    let buttons = widgets::<gtk::Button>(&strip);
    let targets: Vec<_> = buttons
        .iter()
        .filter_map(|button| {
            Some((
                button.action_name()?.to_string(),
                button.action_target_value()?.get::<(String, String)>()?,
            ))
        })
        .collect();
    assert_eq!(
        targets,
        [
            (
                "win.view-contact".into(),
                ("btc".into(), "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU".into())
            ),
            (
                "win.view-address".into(),
                ("btc".into(), "17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn".into())
            ),
        ]
    );
    assert_eq!(
        labels(&strip),
        [
            "repairs", "Add tag", "Contact", "vendor", "Address", "reserve"
        ]
    );
    let removals: Vec<_> = buttons
        .iter()
        .filter_map(|b| b.tooltip_text())
        .filter(|s| s.starts_with("Remove tag"))
        .collect();
    assert_eq!(removals, ["Remove tag repairs"]);
}
