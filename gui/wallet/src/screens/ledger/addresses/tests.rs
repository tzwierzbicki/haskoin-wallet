use super::*;
use crate::test_support::{funded_network, init, labels, support, widgets};

// Refresh should keep the used bip84 address alone in the list and the balance.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn address_type_and_usage_still_filter_the_list_and_balance_after_refresh() {
    init();
    let rows: Arc<[Address]> = support::address_rows(false).into();
    let (_page, old) = view(
        &funded_network(),
        Unit::Sat,
        rows.clone(),
        TagLocks::default(),
        None,
    );
    assert!(old.kind.is_visible());
    old.kind.set_selected(2);
    old.usage.set_selected(1);
    let (page, new) = view(
        &funded_network(),
        Unit::Sat,
        rows,
        TagLocks::default(),
        Some(old),
    );
    assert_eq!(new.selected().unwrap().label, "Invoice 16");
    assert!(
        labels(&page)
            .windows(3)
            .any(|l| l == ["1 of 4 addresses", "Balance", "0 sat"])
    );
}

// Clear should restore all change addresses even if the chosen type has no change.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn clear_removes_the_address_type_filter_without_switching_to_receiving() {
    init();
    let mut rows = support::address_rows(false);
    rows.extend(support::address_rows(true));
    let (page, register) = view(
        &funded_network(),
        Unit::Sat,
        rows.into(),
        TagLocks::default(),
        None,
    );
    register.kind.set_selected(2);
    register.chain.set_active_name(Some("Change"));
    assert!(labels(&page).iter().any(|s| s == "0 of 1 address"));
    let clear = crate::test_support::edit::Wallet::button(&page, "Clear");
    assert!(clear.is_sensitive());
    clear.emit_clicked();
    assert!(!clear.is_sensitive());
    assert_eq!(register.sheet.selection.n_items(), 1);
    assert_eq!(register.selected().unwrap().derivation, "/1/0");
}

// If only one account remains, a hidden choice must not hide its addresses.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_single_account_has_no_address_type_filter() {
    init();
    let (_page, old) = view(
        &funded_network(),
        Unit::Sat,
        support::address_rows(false).into(),
        TagLocks::default(),
        None,
    );
    old.kind.set_selected(1);
    let mut btc = funded_network();
    btc.accounts = vec!["bip84".into()];
    btc.synced = false;
    btc.last_sync = None;
    let (_page, new) = view(
        &btc,
        Unit::Sat,
        support::unsynced_addresses().into(),
        TagLocks::default(),
        Some(old),
    );
    assert!(!new.kind.is_visible());
    assert_eq!(new.selected().unwrap().label, "Invoice 17");
}

// Cancelling a lock check or switching addresses should leave only the final request to save.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn pending_tag_removals_do_not_survive_cancellation_or_a_change_of_address() {
    use crate::test_support::{edit::Wallet, sync::wait_for};
    use std::{cell::RefCell, rc::Rc};

    init();
    let rows = support::address_rows(false);
    let fake = support::FakeHw::serving(&[("tags --json", support::TAGS, 0)]);
    let (page, register) = view(
        &funded_network(),
        Unit::Sat,
        rows.into(),
        TagLocks::read(&fake.client()),
        None,
    );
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
    register.sheet.selection.set_selected(2);
    let first = Wallet::icon(&pane, "Remove tag sales");
    wait_for(|| first.is_mapped()).await;
    first.emit_clicked();
    assert!(register.edits.cancel());
    assert!(first.is_sensitive());
    first.emit_clicked();
    register.sheet.selection.set_selected(3);
    let second = Wallet::icon(&pane, "Remove tag sales");
    wait_for(|| second.is_mapped()).await;
    second.emit_clicked();
    wait_for(|| second.is_sensitive()).await;
    assert_eq!(
        *writes.borrow(),
        [hw_client::Edit::Tag {
            record: hw_client::Record::Address {
                network: "btc".into(),
                address: "bc1qcr37xen3a7xlk6c236r5glvp6vpp7ezaggy3dn".into(),
            },
            tag: "sales".into(),
            add: false,
        }]
    );
    window.destroy();
}

// A short window should show the tag controls first and the entire QR code below them.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn the_full_address_code_fits_below_the_tag_controls() {
    init();
    let (page, register) = view(
        &funded_network(),
        Unit::Sat,
        support::address_rows(false).into(),
        TagLocks::default(),
        None,
    );
    let window = adw::Window::builder()
        .content(&page)
        .default_width(1100)
        .default_height(400)
        .build();
    window.present();
    gtk::test_widget_wait_for_draw(&window);
    let pane = register.sheet.panes.sidebar().unwrap();
    let scroll = &widgets::<gtk::ScrolledWindow>(&pane)[0];
    let body = scroll.compute_bounds(&pane).unwrap();
    let code = widgets::<gtk::DrawingArea>(&pane)[0]
        .compute_bounds(&pane)
        .unwrap();
    let [edit, add, remove] = ["Edit label", "Add tag", "Remove tag ● reserve"].map(|name| {
        let button = widgets::<gtk::Button>(&pane)
            .into_iter()
            .find(|b| b.tooltip_text().as_deref() == Some(name))
            .unwrap();
        assert!(button.is_mapped());
        button.compute_bounds(&pane).unwrap()
    });
    assert!(code.y() >= body.y());
    assert!(code.y() + code.height() <= body.y() + body.height());
    assert!(edit.y() < remove.y());
    assert!(remove.y() + remove.height() <= code.y());
    assert!(add.y() + add.height() <= code.y());
    assert!(remove.x() < add.x());
    assert!(remove.y() + remove.height() <= pane.height() as f32);
    window.close();
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn change_has_its_own_selection_and_total_after_a_unit_change() {
    init();
    let mut rows = support::address_rows(false);
    rows.extend(support::address_rows(true));
    let (page, old) = view(
        &funded_network(),
        Unit::Coin,
        rows.clone().into(),
        TagLocks::default(),
        None,
    );
    // 2,000 + 50,000 sat received and still held, excluding 7,000 sat change.
    assert!(
        labels(&page)
            .windows(3)
            .any(|l| l == ["4 addresses", "Balance", "0.00052000 btc"])
    );
    old.chain.set_active_name(Some("Change"));
    assert_eq!(old.sheet.selection.n_items(), 1);
    let (page, new) = view(
        &funded_network(),
        Unit::Sat,
        rows.into(),
        TagLocks::default(),
        Some(old),
    );
    assert_eq!(
        new.selected().unwrap().address,
        "17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn"
    );
    assert!(
        labels(&page)
            .windows(3)
            .any(|l| l == ["1 address", "Balance", "7 000 sat"])
    );
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn an_emptied_address_still_appears_under_used() {
    init();
    let (_page, register) = view(
        &funded_network(),
        Unit::Sat,
        support::address_rows(false).into(),
        TagLocks::default(),
        None,
    );
    register.sheet.search.set_text("SALES bip84/0");
    register.usage.set_selected(1);
    assert_eq!(register.sheet.selection.n_items(), 1);
    let text = labels(&register.sheet.panes.sidebar().unwrap());
    for expected in ["Invoice 16", "Used", "8 000 sat", "0 sat", "bip84/0/0"] {
        assert!(
            text.iter().any(|label| label == expected),
            "Missing {expected}"
        );
    }
    register.usage.set_selected(2);
    assert_eq!(register.sheet.selection.n_items(), 1);
    assert_eq!(
        register.selected().unwrap().address,
        "bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc"
    );
}

#[gtk::test]
#[ignore = "requires an isolated display and clipboard"]
async fn an_unsynced_address_can_be_copied_without_claiming_it_is_unused() {
    init();
    let mut btc = funded_network();
    btc.synced = false;
    btc.last_sync = None;
    let (page, register) = view(
        &btc,
        Unit::Sat,
        support::unsynced_addresses().into(),
        TagLocks::default(),
        None,
    );
    let inspector = register.sheet.panes.sidebar().unwrap();
    let text = labels(&inspector);
    assert!(text.iter().any(|s| s == "Not synced"));
    assert!(!text.iter().any(|s| s == "Unused" || s.ends_with(" sat")));
    let copy = widgets::<gtk::Button>(&page)
        .into_iter()
        .find(|b| b.tooltip_text().as_deref() == Some("Copy Receiving address"))
        .unwrap();
    copy.emit_clicked();
    let value = copy.clipboard().read_text_future().await.unwrap().unwrap();
    assert_eq!(value.as_str(), "bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc");
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn switching_between_empty_search_results_updates_the_count_and_leaves_no_copy_target() {
    init();
    let mut rows = support::address_rows(false);
    rows.extend(support::address_rows(true));
    let (page, register) = view(
        &funded_network(),
        Unit::Coin,
        rows.into(),
        TagLocks::default(),
        None,
    );
    register.sheet.search.set_text("no matches");
    assert!(labels(&page).iter().any(|s| s == "0 of 4 addresses"));
    register.chain.set_active_name(Some("Change"));
    let inspector = register.sheet.panes.sidebar().unwrap();
    assert!(widgets::<gtk::DrawingArea>(&inspector).is_empty());
    assert!(
        !widgets::<gtk::Button>(&inspector)
            .iter()
            .any(|b| b.has_css_class("copy-value"))
    );
    assert!(labels(&page).iter().any(|s| s == "0 of 1 address"));
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn refresh_follows_the_full_address_when_two_accounts_share_a_derivation() {
    init();
    let mut rows = support::address_rows(false);
    let (_page, old) = view(
        &funded_network(),
        Unit::Sat,
        rows.clone().into(),
        TagLocks::default(),
        None,
    );
    old.sheet.search.set_text("/0/1");
    old.sheet.selection.set_selected(1);
    rows.reverse();
    let (_page, new) = view(
        &funded_network(),
        Unit::Sat,
        rows.into(),
        TagLocks::default(),
        Some(old),
    );
    assert_eq!(new.sheet.selection.n_items(), 2);
    assert_eq!(new.sheet.selection.selected(), 0);
    assert_eq!(
        new.selected().unwrap().address,
        "bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc"
    );
}

// A 34-character BIP44 address should fit beside its copy button without breaking or truncating.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn a_bip44_receiving_address_fits_on_one_line() {
    init();
    let settings = gtk::Settings::default().unwrap();
    let original = settings.gtk_font_name();
    settings.set_gtk_font_name(Some("Adwaita Sans 11"));
    let (page, register) = view(
        &funded_network(),
        Unit::Sat,
        support::address_rows(false).into(),
        TagLocks::default(),
        None,
    );
    register.inspect(0);
    let window = adw::Window::builder()
        .content(&page)
        .default_width(1100)
        .default_height(720)
        .build();
    window.present();
    let inspector = register.sheet.panes.sidebar().unwrap();
    let address = widgets::<gtk::Label>(&inspector)
        .into_iter()
        .find(|label| label.text() == "1BoatSLRHtKNngkdXEeobR76b53LETtpyT")
        .unwrap();
    crate::test_support::sync::wait_for(|| address.is_mapped() && address.width() > 0).await;
    let lines = address.layout().line_count();
    let truncated = address.layout().is_ellipsized();
    window.close();
    settings.set_gtk_font_name(original.as_deref());
    assert_eq!(lines, 1);
    assert!(!truncated);
}

#[gtk::test]
#[ignore = "requires an isolated display"]
async fn enter_moves_to_the_result_and_a_long_label_stays_inside_the_inspector() {
    init();
    let mut rows = support::address_rows(false);
    rows[2].label = "Invoice with a long customer reference ".repeat(9);
    let (page, register) = view(
        &funded_network(),
        Unit::Sat,
        rows.into(),
        TagLocks::default(),
        None,
    );
    let window = adw::Window::builder()
        .content(&page)
        .default_width(1100)
        .default_height(720)
        .build();
    window.present();
    glib::timeout_future(std::time::Duration::from_millis(100)).await;
    let search = &register.sheet.search;
    search.grab_focus();
    search.set_text("customer sales");
    search.emit_activate();
    glib::timeout_future(std::time::Duration::from_millis(100)).await;
    assert_eq!(register.sheet.selection.n_items(), 1);
    assert!(
        gtk::prelude::RootExt::focus(&window)
            .unwrap()
            .is_ancestor(&register.sheet.table)
    );
    let inspector = register.sheet.panes.sidebar().unwrap();
    assert_eq!(inspector.width(), 360);
    let label = widgets::<gtk::Label>(&inspector)
        .into_iter()
        .find(|l| l.has_css_class("ledger-inspector-description"))
        .unwrap();
    assert!(label.layout().line_count() > 1);
    assert!(label.width() <= 360);
    window.close();
}

// A change address must offer the inline tag editor but never a label editor.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn change_addresses_accept_only_tags() {
    init();
    let (_page, register) = view(
        &funded_network(),
        Unit::Sat,
        support::address_rows(true).into(),
        TagLocks::default(),
        None,
    );
    register.chain.set_active_name(Some("Change"));
    let pane = register.sheet.panes.sidebar().unwrap();
    let buttons = widgets::<gtk::Button>(&pane);
    assert!(
        buttons
            .iter()
            .any(|b| b.tooltip_text().as_deref() == Some("Add tag"))
    );
    assert!(
        !buttons
            .iter()
            .any(|b| b.tooltip_text().as_deref() == Some("Edit label"))
    );
}

// A link to change must open the change address, even in a folded inspector.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn a_tag_source_opens_the_change_address_in_a_narrow_window() {
    init();
    let mut rows = support::address_rows(false);
    rows.extend(support::address_rows(true));
    let (page, register) = view(
        &funded_network(),
        Unit::Sat,
        rows.into(),
        TagLocks::default(),
        None,
    );
    register.inspect(4);
    let window = adw::Window::builder()
        .content(&page)
        .default_width(640)
        .default_height(480)
        .build();
    window.present();
    crate::test_support::sync::wait_for(|| {
        register.sheet.panes.is_collapsed() && register.sheet.panes.shows_sidebar()
    })
    .await;
    assert_eq!(register.chain.active_name().as_deref(), Some("Change"));
    assert_eq!(
        register.selected().unwrap().address,
        "17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn"
    );
    window.close();
}
