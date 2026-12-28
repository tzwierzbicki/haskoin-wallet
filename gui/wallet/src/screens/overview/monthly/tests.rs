use super::*;
use crate::test_support::{chart_networks, init, labels, monthly_activity, widgets};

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
    let panel = view(&networks, &activity.monthly, Unit::Coin, &selected).unwrap();
    widgets::<adw::ToggleGroup>(&panel)[0].set_active_name(Some("bch"));
    let redrawn = view(&networks, &activity.monthly, Unit::Sat, &selected).unwrap();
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
    let panel = view(
        &networks,
        &monthly_activity().monthly,
        Unit::Coin,
        &Rc::default(),
    )
    .unwrap();
    assert!(labels(&panel).iter().any(|s| s == "BTC"));
    assert!(!labels(&panel).iter().any(|s| s == "bch" || s == "BCH"));
}

#[gtk::test]
#[ignore = "requires an isolated display"]
fn the_chart_runs_from_september_to_february_across_the_year_boundary() {
    init();
    let chart = page("btc", &monthly_activity().monthly["btc"].months, Unit::Coin);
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
    let chart = page("bch", &monthly_activity().monthly["bch"].months, Unit::Coin);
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
        &monthly_activity().monthly,
        Unit::Coin,
        &Rc::default(),
    )
    .unwrap();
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
