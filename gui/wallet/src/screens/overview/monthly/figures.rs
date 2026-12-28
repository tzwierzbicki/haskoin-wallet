//! Show exact amounts in newest-first order, including quiet months.

use super::{Month, Summary, Unit, label, month_name, plot};
use crate::format::amount;
use adw::prelude::*;

const HEADINGS: [&str; 5] = [
    "Transactions",
    "Incoming",
    "Outgoing",
    "Fees",
    "Closing balance",
];

pub(super) fn dialog(title: &str, summary: &Summary, unit: Unit, note: &str) -> adw::Dialog {
    let view = adw::ToolbarView::new();
    let bar = adw::HeaderBar::new();
    bar.set_title_widget(Some(&label(title, "heading")));
    view.add_top_bar(&bar);
    let months = &summary.months;
    let table = table(months, unit);
    table.attach(
        &label(note.trim_start_matches("* "), "subtle"),
        0,
        months.len() as i32 + 2,
        6,
        1,
    );
    if !summary.balances.is_empty() {
        let row = months.len() as i32 + 3;
        table.attach(&label("Confirmed balance", "subtle"), 0, row, 2, 1);
        table.attach(&plot::history(summary), 2, row, 4, 1);
    }
    let scroll = gtk::ScrolledWindow::builder()
        .focusable(true)
        .propagate_natural_height(true)
        .child(&table)
        .build();
    view.set_content(Some(&scroll));
    adw::Dialog::builder()
        .title(title)
        .content_width(840)
        .focus_widget(&scroll)
        .child(&view)
        .build()
}

fn table(months: &[Month], unit: Unit) -> gtk::Grid {
    let grid = gtk::Grid::new();
    grid.add_css_class("monthly-table");
    let cell = |column: i32, row: i32, text: &str| {
        let value = label(text, if row == 0 { "heading" } else { "monthly-cell" });
        value.set_xalign(if column == 0 { 0. } else { 1. });
        value.set_hexpand(true);
        value.set_selectable(row != 0);
        grid.attach(&value, column, row, 1, 1);
    };
    cell(0, 0, "Month");
    for (column, text) in HEADINGS.iter().enumerate() {
        cell(column as i32 + 1, 0, text);
    }
    for (index, month) in months.iter().rev().enumerate() {
        let row = index as i32 + 1;
        let suffix = if month.partial { " (partial)" } else { "" };
        cell(
            0,
            row,
            &format!("{} {}{suffix}", month_name(month), month.year),
        );
        if let Some(f) = &month.figures {
            cell(1, row, &f.transactions.to_string());
            for (column, value) in [f.incoming, f.outgoing, f.fees, f.closing]
                .into_iter()
                .enumerate()
            {
                cell(column as i32 + 2, row, &amount(value, unit));
            }
        } else {
            grid.attach(&label("History unavailable", "subtle"), 1, row, 5, 1);
        }
    }
    let note = label("Outgoing includes fees paid by this portfolio.", "subtle");
    grid.attach(&note, 0, months.len() as i32 + 1, 6, 1);
    grid
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_support::{init, labels, monthly_activity, statement, support};

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn the_newest_statement_shows_the_fee_already_included_in_outgoing() {
        init();
        let table = table(&monthly_activity()["btc"].months, Unit::Sat);
        assert_eq!(
            &labels(&table)[6..12],
            ["Feb 2024", "1", "0", "41 000", "1 000", "9 000"]
        );
    }

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn january_has_no_transactions_and_keeps_decembers_closing_balance() {
        init();
        let table = table(&monthly_activity()["btc"].months, Unit::Coin);
        assert!(labels(&table).windows(6).any(|line| line
            == [
                "Jan 2024",
                "0",
                "0.00000000",
                "0.00000000",
                "0.00000000",
                "0.00050000"
            ]));
    }

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn the_october_receipt_and_midnight_payment_stay_in_their_statement_months() {
        init();
        let table = table(&monthly_activity()["btc"].months, Unit::Sat);
        assert!(labels(&table).windows(12).any(|line| line
            == [
                "Nov 2023",
                "3",
                "50 000",
                "100 000",
                "2 000",
                "0",
                "Oct 2023",
                "4",
                "100 000",
                "100 000",
                "2 000",
                "50 000"
            ]));
    }

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn a_missing_month_has_no_invented_amounts_or_balance() {
        init();
        let table = table(&monthly_activity()["bch"].months, Unit::Bit);
        assert!(
            labels(&table)
                .windows(2)
                .any(|line| line == ["Dec 2023", "History unavailable"])
        );
    }

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn only_the_payers_statement_includes_the_transfer_fee() {
        init();
        let payer = statement(support::TRANSFER_PAYER, 0);
        let receiver = statement(support::TRANSFER_RECEIVER, 1);
        // The payer sends 40,000 sat plus 1,000 sat from 50,000 sat.
        assert!(
            labels(&table(&payer.months, Unit::Sat))
                .windows(6)
                .any(|row| row == ["Nov 2023", "2", "50 000", "41 000", "1 000", "9 000"])
        );
        assert!(
            labels(&table(&receiver.months, Unit::Sat))
                .windows(6)
                .any(|row| row == ["Nov 2023", "1", "40 000", "0", "0", "40 000"])
        );
    }

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn an_older_sync_marks_its_last_month_partial_and_leaves_later_months_blank() {
        init();
        let summary = statement(support::BEHIND_ACTIVITY, 1);
        let text = labels(&table(&summary.months, Unit::Sat));
        assert_eq!(
            &text[6..16],
            [
                "Jan 2024",
                "History unavailable",
                "Dec 2023",
                "History unavailable",
                "Nov 2023 (partial)",
                "1",
                "40 000",
                "0",
                "0",
                "40 000"
            ]
        );
    }
}
