//! Show exact amounts in newest-first order, including quiet months.

use super::{Month, Unit, label, month_name};
use crate::format::amount;
use adw::prelude::*;

const HEADINGS: [&str; 5] = [
    "Transactions",
    "Incoming",
    "Outgoing",
    "Fees",
    "Closing balance",
];

pub(super) fn dialog(title: &str, months: &[Month], unit: Unit) -> adw::Dialog {
    let view = adw::ToolbarView::new();
    let bar = adw::HeaderBar::new();
    bar.set_title_widget(Some(&label(title, "heading")));
    view.add_top_bar(&bar);
    let table = table(months, unit);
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
        cell(0, row, &format!("{} {}", month_name(month), month.year));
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
    use crate::test_support::{init, labels, monthly_activity};

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn the_newest_statement_shows_the_fee_already_included_in_outgoing() {
        init();
        let table = table(&monthly_activity().monthly["btc"].months, Unit::Sat);
        assert_eq!(
            &labels(&table)[6..12],
            ["Feb 2024", "1", "0", "41 000", "1 000", "9 000"]
        );
    }

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn january_has_no_transactions_and_keeps_decembers_closing_balance() {
        init();
        let table = table(&monthly_activity().monthly["btc"].months, Unit::Coin);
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
        let table = table(&monthly_activity().monthly["btc"].months, Unit::Sat);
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
        let table = table(&monthly_activity().monthly["bch"].months, Unit::Bit);
        assert!(
            labels(&table)
                .windows(2)
                .any(|line| line == ["Dec 2023", "History unavailable"])
        );
    }
}
