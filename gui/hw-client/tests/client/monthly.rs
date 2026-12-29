use hw_client::{Day, Error, MonthFigures, Unconfirmed};
use serde_json::{Value, json};

use super::EMPTY_SCOPED_LISTS;
use super::support::{
    BEHIND_ACTIVITY, FUNDED_ACTIVITY, FakeHw, MONTHLY_ARGS, TRANSFER_PAYER, TRANSFER_RECEIVER,
    UNSYNCED_ACTIVITY, monthly,
};

const LATE_ACTIVITY: &str = include_str!("../fixtures/activity-behind.json");

#[test]
fn monthly_activity_names_the_scope_without_probing_the_terminal_selection() {
    let fake = FakeHw::new(&format!(
        r#"
printf '%s\n' "$*" >> "$0.calls"
case "$*" in
  '{MONTHLY_ARGS}') echo '{FUNDED_ACTIVITY}';;
  *) exit 91;;
esac
"#
    ));
    fake.client()
        .monthly(super::support::scope(0, 0), &["btc", "bch"])
        .unwrap();
    assert_eq!(
        std::fs::read_to_string(fake.directory.join("hw fixture.calls")).unwrap(),
        "activity --in-wallet bc560f95 --in-portfolio 0 --json\n"
    );
}

#[test]
fn confirmed_balances_keep_their_dates_and_unconfirmed_activity_stays_separate() {
    let summaries = monthly(FUNDED_ACTIVITY, 0)
        .client()
        .monthly(super::support::scope(0, 0), &["btc"])
        .unwrap();
    let summary = &summaries["btc"];
    assert_eq!(summary.through.to_string(), "2024-01-02");
    assert_eq!(summary.balances.len(), 1);
    assert_eq!(summary.balances[0].day.to_string(), "2023-11-14");
    // 120,000 sat incoming less 41,000 sat outgoing leaves 79,000 sat.
    assert_eq!(summary.balances[0].balance, 79000);
    assert_eq!(summary.months[2].figures.as_ref().unwrap().closing, 79000);
    assert_eq!(
        summary.unconfirmed,
        Unconfirmed {
            count: 1,
            amount: 20000,
        }
    );
}

#[test]
fn monthly_transfer_figures_keep_the_fee_with_the_payer() {
    let payer = monthly(TRANSFER_PAYER, 0)
        .client()
        .monthly(super::support::scope(0, 0), &["btc"])
        .unwrap();
    let receiver = monthly(TRANSFER_RECEIVER, 1)
        .client()
        .monthly(super::support::scope(0, 1), &["btc"])
        .unwrap();
    // The payer receives 50,000 sat and sends 40,000 sat with a 1,000 sat fee.
    assert_eq!(
        payer["btc"].months[0].figures,
        Some(MonthFigures {
            transactions: 2,
            incoming: 50000,
            outgoing: 41000,
            fees: 1000,
            closing: 9000,
        })
    );
    assert_eq!(
        receiver["btc"].months[0].figures,
        Some(MonthFigures {
            transactions: 1,
            incoming: 40000,
            outgoing: 0,
            fees: 0,
            closing: 40000,
        })
    );
}

#[test]
fn complete_months_with_no_activity_keep_zero_figures() {
    let summaries = monthly(FUNDED_ACTIVITY, 0)
        .client()
        .monthly(super::support::scope(0, 0), &["btc"])
        .unwrap();
    let december = &summaries["btc"].months[1];
    assert_eq!(
        (december.year, december.month, december.partial),
        (2023, 12, false)
    );
    assert_eq!(
        december.figures,
        Some(MonthFigures {
            transactions: 0,
            incoming: 0,
            outgoing: 0,
            fees: 0,
            closing: 79000,
        })
    );
}

#[test]
fn a_portfolio_behind_keeps_its_own_partial_month_and_gaps() {
    let summaries = monthly(BEHIND_ACTIVITY, 1)
        .client()
        .monthly(super::support::scope(0, 1), &["btc"])
        .unwrap();
    let summary = &summaries["btc"];
    assert_eq!(summary.through.to_string(), "2023-11-20");
    let months: Vec<_> = summary
        .months
        .iter()
        .map(|month| {
            (
                month.year,
                month.month,
                month.partial,
                month.figures.as_ref().map(|figures| figures.closing),
            )
        })
        .collect();
    assert_eq!(
        months,
        [
            (2023, 11, true, Some(40000)),
            (2023, 12, false, None),
            (2024, 1, false, None)
        ]
    );
}

#[test]
fn a_requested_network_without_a_group_can_have_no_summary() {
    let summaries = monthly(UNSYNCED_ACTIVITY, 0)
        .client()
        .monthly(super::support::scope(0, 0), &["btc", "btctest"])
        .unwrap();
    assert_eq!(
        summaries.keys().map(String::as_str).collect::<Vec<_>>(),
        ["btc"]
    );
}

#[test]
fn an_unrequested_network_has_no_summary() {
    let fake = monthly(UNSYNCED_ACTIVITY, 0);
    assert!(
        fake.client()
            .monthly(super::support::scope(0, 0), &["btctest"])
            .unwrap()
            .is_empty()
    );
}

#[test]
fn an_explicit_unsynced_reply_invalidates_the_read_for_an_expected_synced_network() {
    let fake = monthly(UNSYNCED_ACTIVITY, 0);
    assert!(matches!(
        fake.client()
            .monthly(super::support::scope(0, 0), &["btc", "bch"]),
        Err(Error::InvalidResponse {
            command: "activity"
        })
    ));
}

#[test]
fn an_old_sync_can_leave_the_two_newest_months_uncovered() {
    let summaries = monthly(LATE_ACTIVITY, 0)
        .client()
        .monthly(super::support::scope(0, 0), &["btc"])
        .unwrap();
    let summary = &summaries["btc"];
    assert_eq!(summary.through.to_string(), "2024-01-02");
    assert_eq!(summary.months[0].figures.as_ref().unwrap().closing, 79000);
    assert!(summary.months[0].partial);
    assert!(summary.months[1].figures.is_none());
    assert!(summary.months[2].figures.is_none());
}

#[test]
fn an_empty_network_scope_needs_no_commands() {
    let fake = FakeHw::new("exit 91");
    assert!(
        fake.client()
            .monthly(super::support::scope(0, 0), &[])
            .unwrap()
            .is_empty()
    );
}

#[test]
fn monthly_activity_does_not_depend_on_the_terminal_selection() {
    let fake = FakeHw::new(EMPTY_SCOPED_LISTS);
    assert!(
        fake.client()
            .monthly(super::support::scope(1, 2), &["btc"])
            .unwrap()
            .is_empty()
    );
}

#[test]
fn monthly_groups_must_belong_to_the_requested_wallet_and_portfolio() {
    let reply: Value = serde_json::from_str(FUNDED_ACTIVITY).unwrap();
    for field in ["wallet", "portfolio"] {
        let mut wrong = reply.clone();
        wrong["groups"][0][field] = json!(5);
        let fake = monthly(&wrong.to_string(), 0);
        assert!(matches!(
            fake.client().monthly(super::support::scope(0, 0), &["btc"]),
            Err(Error::InvalidResponse {
                command: "activity"
            })
        ));
    }
}

#[test]
fn a_network_can_appear_only_once_in_the_activity_reply() {
    let mut reply: Value = serde_json::from_str(FUNDED_ACTIVITY).unwrap();
    let groups = reply["groups"].as_array_mut().unwrap();
    groups.push(groups[0].clone());
    let fake = monthly(&reply.to_string(), 0);
    assert!(matches!(
        fake.client().monthly(super::support::scope(0, 0), &["btc"]),
        Err(Error::InvalidResponse {
            command: "activity"
        })
    ));
}

#[test]
fn a_covered_month_must_have_all_figures() {
    let mut reply: Value = serde_json::from_str(FUNDED_ACTIVITY).unwrap();
    reply["groups"][0]["months"][0]
        .as_object_mut()
        .unwrap()
        .remove("closing");
    let fake = monthly(&reply.to_string(), 0);
    assert!(matches!(
        fake.client().monthly(super::support::scope(0, 0), &["btc"]),
        Err(Error::InvalidResponse {
            command: "activity"
        })
    ));
}

#[test]
fn a_monthly_reply_cannot_exceed_the_overview_window() {
    let mut reply: Value = serde_json::from_str(BEHIND_ACTIVITY).unwrap();
    let months = reply["groups"][0]["months"].as_array_mut().unwrap();
    for month in 2..=5 {
        months.push(json!({"year": 2024, "month": month, "coverage": "none"}));
    }
    let fake = monthly(&reply.to_string(), 1);
    assert!(matches!(
        fake.client().monthly(super::support::scope(0, 1), &["btc"]),
        Err(Error::InvalidResponse {
            command: "activity"
        })
    ));
}

#[test]
fn a_month_after_the_sync_date_cannot_supply_figures() {
    let mut reply: Value = serde_json::from_str(BEHIND_ACTIVITY).unwrap();
    reply["groups"][0]["months"][1]["incoming"] = json!(0);
    let fake = monthly(&reply.to_string(), 1);
    assert!(matches!(
        fake.client().monthly(super::support::scope(0, 1), &["btc"]),
        Err(Error::InvalidResponse {
            command: "activity"
        })
    ));
}

#[test]
fn balance_changes_cannot_extend_beyond_the_sync_date() {
    let mut reply: Value = serde_json::from_str(FUNDED_ACTIVITY).unwrap();
    reply["groups"][0]["balances"][0]["day"] = json!("2024-01-03");
    let fake = monthly(&reply.to_string(), 0);
    assert!(matches!(
        fake.client().monthly(super::support::scope(0, 0), &["btc"]),
        Err(Error::InvalidResponse {
            command: "activity"
        })
    ));
}

#[test]
fn calendar_days_preserve_leap_days_and_year_boundaries() {
    for (first, last, distance) in [
        ("2023-12-31", "2024-01-01", 1),
        ("2024-02-28", "2024-03-01", 2),
        ("1900-02-28", "1900-03-01", 1),
        ("2000-02-28", "2000-03-01", 2),
    ] {
        let start = first.parse::<Day>().unwrap();
        let end = last.parse::<Day>().unwrap();
        assert_eq!(start.to_string(), first);
        assert_eq!(end.to_string(), last);
        assert!(start < end);
        assert_eq!(end.ordinal() - start.ordinal(), distance);
    }
}

#[test]
fn calendar_days_reject_invalid_dates_and_noncanonical_spelling() {
    for invalid in [
        "2023-02-29",
        "2024-04-31",
        "2024-01-00",
        "2024-13-01",
        "2024-2-01",
        "+024-01-01",
    ] {
        assert!(invalid.parse::<Day>().is_err(), "Accepted {invalid}");
    }
}
