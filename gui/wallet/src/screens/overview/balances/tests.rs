use super::*;
use crate::test_support::{funded_network, init, labels, network, support, widgets};

// A synced empty network has exact zero amounts and still opens its coin list.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_synced_zero_has_a_known_balance_and_an_empty_coin_list() {
    init();
    let mut btc = network();
    btc.balance.total = 0;
    btc.balance.spendable = 0;
    btc.balance.confirmed = 0;
    btc.balance.coins = 0;
    let page = view(
        &[btc],
        &Default::default(),
        &BTreeMap::new(),
        Unit::Sat,
        &crate::screens::overview::breakpoint(),
    );
    let text = labels(&page);
    assert_eq!(text.iter().filter(|s| s.as_str() == "0").count(), 5);
    let buttons = widgets::<gtk::Button>(&page);
    let coins = buttons
        .iter()
        .find(|b| b.action_name().as_deref() == Some("win.coins"))
        .unwrap();
    assert_eq!(
        coins
            .action_target_value()
            .unwrap()
            .get::<(String, String)>()
            .unwrap(),
        ("btc".into(), "all".into())
    );
}

// Unknown balances must not become zero and only issued addresses can be opened.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_network_that_never_synced_offers_only_addresses_and_no_amounts() {
    init();
    let mut btc = network();
    btc.synced = false;
    btc.last_sync = None;
    let page = view(
        &[btc],
        &Default::default(),
        &BTreeMap::new(),
        Unit::Sat,
        &crate::screens::overview::breakpoint(),
    );
    let text = labels(&page);
    assert!(text.iter().any(|s| s == "Not synced"));
    assert!(
        !text
            .iter()
            .any(|s| s == "sat" || s == "0" || s == "Last sync")
    );
    let buttons = widgets::<gtk::Button>(&page);
    assert_eq!(buttons.len(), 1);
    assert_eq!(buttons[0].action_name().as_deref(), Some("win.addresses"));
    assert_eq!(buttons[0].action_target_value().unwrap().str(), Some("btc"));
}

// An offline network with no sync must explain setup instead of asking for a sync.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn an_offline_unsynced_network_explains_setup_and_keeps_addresses_available() {
    init();
    let mut btc = network();
    btc.synced = false;
    btc.last_sync = None;
    let page = view(
        &[btc],
        &["btc".into()].into(),
        &BTreeMap::new(),
        Unit::Sat,
        &crate::screens::overview::breakpoint(),
    );
    let text = labels(&page);
    for expected in [
        "Offline",
        "Not synced",
        "This network is offline. Configure a server in hw before syncing. Existing addresses are available.",
    ] {
        assert!(text.iter().any(|s| s == expected));
    }
    assert!(!text.iter().any(|s| s == "sat"));
    let buttons = widgets::<gtk::Button>(&page);
    assert_eq!(buttons.len(), 1);
    assert_eq!(buttons[0].action_name().as_deref(), Some("win.addresses"));
}

// Offline mode keeps saved amounts and all three local listing links.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn an_offline_synced_network_keeps_local_balances_and_all_listing_links() {
    init();
    let page = view(
        &[funded_network()],
        &["btc".into()].into(),
        &support::balances(),
        Unit::Sat,
        &crate::screens::overview::breakpoint(),
    );
    let text = labels(&page);
    assert!(text.iter().any(|s| s == "Offline"));
    assert!(text.iter().any(|s| s == "7 000"));
    let buttons = widgets::<gtk::Button>(&page);
    for action in ["win.network", "win.coins", "win.addresses"] {
        assert!(
            buttons
                .iter()
                .any(|b| b.action_name().as_deref() == Some(action))
        );
    }
}

// With no server, opening the details still shows when the wallet synced
// and the earlier time and identity of the block it reached.
#[gtk::test]
#[ignore = "requires an isolated display"]
async fn offline_details_keep_the_sync_time_separate_from_the_block_time() {
    init();
    let page = view(
        &[network()],
        &["btc".into()].into(),
        &BTreeMap::new(),
        Unit::Sat,
        &crate::screens::overview::breakpoint(),
    );
    widgets::<gtk::ToggleButton>(&page)[0].set_active(true);
    let detail = widgets::<adw::WrapBox>(&page).pop().unwrap();
    let saved = detail.last_child().unwrap();
    assert_eq!(
        labels(&saved),
        [
            "Last sync",
            "Completed",
            "2023-11-14 22:30:00 UTC",
            "Block time",
            "2023-11-14 22:13:20 UTC",
            "Block 800002",
            "0000000000000000000000000000000000000000000000000000000000000001",
        ]
    );
    let copy = widgets::<gtk::Button>(&saved).pop().unwrap();
    copy.emit_clicked();
    assert_eq!(
        copy.clipboard().read_text_future().await.unwrap().unwrap(),
        "0000000000000000000000000000000000000000000000000000000000000001"
    );
}

// The disclosure reveals the confirmation breakdown and exact filtered coin links.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn each_unspendable_amount_opens_only_the_coins_it_describes() {
    init();
    let page = view(
        &[funded_network()],
        &Default::default(),
        &support::balances(),
        Unit::Sat,
        &crate::screens::overview::breakpoint(),
    );
    let detail = widgets::<adw::WrapBox>(&page)
        .into_iter()
        .find(|b| b.has_css_class("balance-details"))
        .unwrap();
    assert!(!detail.is_visible());
    widgets::<gtk::ToggleButton>(&page)[0].set_active(true);
    assert!(detail.is_visible());
    let buttons = widgets::<gtk::Button>(&page);
    // Pending payments and tag locks hold 50,000 + 2,000 = 52,000 sat.
    for (reason, expected) in [
        ("unspendable", vec!["52 000", "sat"]),
        ("pending", vec!["Pending payments", "50 000", "sat"]),
        ("tag", vec!["Locked by tag", "2 000", "sat"]),
    ] {
        let button = buttons
            .iter()
            .find(|b| {
                b.action_target_value()
                    .and_then(|v| v.get::<(String, String)>())
                    .is_some_and(|(network, filter)| network == "btc" && filter == reason)
            })
            .unwrap();
        assert_eq!(button.action_name().as_deref(), Some("win.coins"));
        assert_eq!(labels(button), expected);
    }
}

// A nonzero unconfirmed amount remains visible without opening details.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn unconfirmed_funds_are_visible_in_the_network_summary() {
    init();
    let mut btc = funded_network();
    btc.balance.unconfirmed = 1;
    let page = view(
        &[btc],
        &Default::default(),
        &support::balances(),
        Unit::Coin,
        &crate::screens::overview::breakpoint(),
    );
    let summary = widgets::<gtk::Box>(&page)
        .into_iter()
        .find(|b| b.has_css_class("balance-summary"))
        .unwrap();
    assert!(
        labels(&summary)
            .iter()
            .any(|s| s == "Unconfirmed · 0.00000001 btc")
    );
}

// Every amount stays exact and on one line, including the largest input representation.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn very_large_values_keep_all_digits_in_each_unit() {
    init();
    for (unit, expected) in [
        (Unit::Coin, "184 467 440 737.09551615"),
        (Unit::Bit, "184 467 440 737 095 516.15"),
        (Unit::Sat, "18 446 744 073 709 551 615"),
    ] {
        let pair = number(u64::MAX, "btc", unit, "balance-total");
        let value = widgets::<gtk::Label>(&pair)[0].clone();
        assert_eq!(value.text(), expected);
        assert!(!value.wraps());
        assert_eq!(value.ellipsize(), gtk::pango::EllipsizeMode::None);
    }
}

// The last digit of a one-satoshi total must align with that of a longer total.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn totals_of_different_lengths_line_up_across_networks() {
    init();
    let table = view(
        &crate::test_support::chart_networks(),
        &Default::default(),
        &BTreeMap::new(),
        Unit::Sat,
        &crate::screens::overview::breakpoint(),
    );
    let window = adw::Window::builder()
        .content(&table)
        .default_width(1128)
        .build();
    window.present();
    gtk::test_widget_wait_for_draw(&window);
    let totals: Vec<_> = widgets::<gtk::Label>(&table)
        .into_iter()
        .filter(|l| l.has_css_class("balance-total") && l.is_mapped())
        .collect();
    assert_eq!(totals.len(), 2);
    assert_eq!(totals[0].text(), "9 000");
    assert_eq!(totals[1].text(), "1");
    let first = totals[0].compute_bounds(&table).unwrap();
    let second = totals[1].compute_bounds(&table).unwrap();
    assert!(first.width() > second.width());
    assert_eq!(first.x() + first.width() - second.x() - second.width(), 0.);
    window.close();
}

// Every group should start its values at the same offset, even when Last sync wraps.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn balance_details_share_a_value_column_when_wrapped() {
    init();
    let breakdown = details(
        &funded_network(),
        support::balances().get("btc"),
        Unit::Coin,
    );
    let window = adw::Window::builder()
        .content(&breakdown)
        .default_width(640)
        .build();
    window.present();
    gtk::test_widget_wait_for_draw(&window);
    let rows: Vec<_> = widgets::<gtk::Box>(&breakdown)
        .into_iter()
        .filter(|row| row.has_css_class("balance-detail-row"))
        .collect();
    assert_eq!(rows.len(), 7);
    let mut offsets = Vec::new();
    for row in rows {
        let key = row.first_child().unwrap().compute_bounds(&row).unwrap();
        let value = row.last_child().unwrap().compute_bounds(&row).unwrap();
        offsets.push(value.x() - key.x());
    }
    assert!(offsets.iter().all(|x| *x == offsets[0]), "{offsets:?}");
    window.close();
}

// A wide window should leave the two amounts in one compact column beside their labels.
#[gtk::test]
#[ignore = "requires an isolated display"]
fn confirmation_amounts_stay_together_near_their_labels_in_a_wide_window() {
    init();
    let breakdown = details(&network(), None, Unit::Sat);
    let window = adw::Window::builder()
        .content(&breakdown)
        .default_width(1750)
        .build();
    window.present();
    gtk::test_widget_wait_for_draw(&window);
    let amounts: Vec<_> = widgets::<gtk::Label>(&breakdown)
        .into_iter()
        .filter(|label| label.has_css_class("balance-detail-amount"))
        .map(|label| label.compute_bounds(&breakdown).unwrap())
        .collect();
    assert_eq!(amounts.len(), 2);
    let confirmed = amounts[0].x() + amounts[0].width();
    let unconfirmed = amounts[1].x() + amounts[1].width();
    assert_eq!(confirmed - unconfirmed, 0.);
    assert!(
        confirmed < 350.,
        "The last digit is {confirmed} px from the left"
    );
    window.close();
}
