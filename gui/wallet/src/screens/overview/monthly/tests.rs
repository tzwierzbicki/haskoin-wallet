use super::*;
use crate::test_support::{
    chart_networks, init, labels, monthly_activity, statement, support, widgets,
};

#[gtk::test]
#[ignore = "requires an isolated display"]
fn without_monthly_data_the_existing_overview_needs_no_extra_controls() {
    init();
    assert!(
        view(
            &chart_networks(),
            &BTreeMap::new(),
            Unit::Coin,
            &Rc::default()
        )
        .is_none()
    );
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_unit_change_keeps_the_selected_network_and_its_own_figures() {
    init();
    let activity = monthly_activity();
    let selected = Rc::default();
    let networks = chart_networks();
    let panel = view(&networks, &activity, Unit::Coin, &selected).unwrap();
    widgets::<adw::ToggleGroup>(&panel)[0].set_active_name(Some("bch"));
    let redrawn = view(&networks, &activity, Unit::Sat, &selected).unwrap();
    let stack = &widgets::<gtk::Stack>(&redrawn)[0];
    assert_eq!(stack.visible_child_name().as_deref(), Some("bch"));
    let chart = stack.visible_child().unwrap();
    assert!(
        widgets::<gtk::Box>(&chart).iter().any(
            |w| w.tooltip_text().as_deref() == Some("Jan 2024\nIncoming 1 sat\nOutgoing 0 sat")
        )
    );
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_network_that_never_synced_cannot_supply_a_chart() {
    init();
    let mut networks = chart_networks();
    networks[1].synced = false;
    networks[1].last_sync = None;
    let panel = view(&networks, &monthly_activity(), Unit::Coin, &Rc::default()).unwrap();
    assert!(labels(&panel).iter().any(|s| s == "BTC"));
    assert!(!labels(&panel).iter().any(|s| s == "bch" || s == "BCH"));
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn the_chart_runs_from_september_to_february_across_the_year_boundary() {
    init();
    let chart = page("btc", &monthly_activity()["btc"], Unit::Coin);
    let months: Vec<_> = widgets::<gtk::Label>(&chart)
        .into_iter()
        .filter(|label| label.has_css_class("monthly-month"))
        .map(|label| label.text())
        .collect();
    assert_eq!(months, ["Sep", "Oct", "Nov", "Dec", "Jan", "Feb"]);
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn a_gap_in_the_chart_is_not_a_quiet_month() {
    init();
    let chart = page("bch", &monthly_activity()["bch"], Unit::Coin);
    let text = labels(&chart);
    assert!(text.windows(2).any(|line| line == ["—", "Dec"]));
    assert!(text.iter().any(|s| s == "—  History unavailable"));
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn view_figures_opens_the_selected_bitcoin_cash_months() {
    init();
    let panel = view(
        &chart_networks(),
        &monthly_activity(),
        Unit::Coin,
        &Rc::default(),
    )
    .unwrap();
    // The balance history belongs in the figures dialog only.
    assert!(widgets::<gtk::DrawingArea>(&panel).is_empty());
    let window = adw::Window::builder()
        .content(&panel)
        .default_width(640)
        .default_height(480)
        .build();
    window.present();
    widgets::<adw::ToggleGroup>(&panel)[0].set_active_name(Some("bch"));
    let button = widgets::<gtk::Button>(&panel)
        .into_iter()
        .find(|button| button.label().as_deref() == Some("View figures") && button.is_mapped())
        .unwrap();
    button.emit_clicked();
    let dialog = window.visible_dialog().unwrap();
    assert_eq!(widgets::<gtk::DrawingArea>(&dialog).len(), 1);
    assert_eq!(
        dialog.title().as_str(),
        "Monthly activity · Bitcoin Cash (bch)"
    );
    assert!(labels(&dialog).windows(6).any(|line| line
        == [
            "Jan 2024",
            "1",
            "0.00000001",
            "0.00000000",
            "0.00000000",
            "0.00000001"
        ]));
    window.close();
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn the_chart_names_the_partial_month_and_the_unconfirmed_amount_left_out() {
    init();
    let summary = statement(support::FUNDED_ACTIVITY, 0);
    let chart = page("btc", &summary, Unit::Sat);
    let text = labels(&chart);
    assert!(text.iter().any(|s| s == "Jan*"));
    assert!(text.iter().any(|s| s == "* Partial month through 2024-01-02 · Excludes 1 unconfirmed transaction (+20 000 sat)"));
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn the_balance_tooltip_shows_the_first_change_and_the_last_sync_day() {
    init();
    let summary = statement(support::UNSYNCED_ACTIVITY, 0);
    let line = plot::history(&summary);
    assert_eq!(
        line.tooltip_text().as_deref(),
        Some("Confirmed balance · 2023-11-14 to 2024-01-02")
    );
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn six_uncovered_months_show_six_gaps_without_a_zero_amount() {
    init();
    let mut summary = monthly_activity().remove("btc").unwrap();
    summary.through = "2023-08-31".parse().unwrap();
    summary.balances.clear();
    for month in &mut summary.months {
        month.figures = None;
    }
    let chart = page("btc", &summary, Unit::Sat);
    let text = labels(&chart);
    assert_eq!(text.iter().filter(|s| *s == "—").count(), 6);
    assert!(!text.iter().any(|s| s == "0"));
}
