//! The files `hw` writes for an accountant, and the command line that
//! writes each: a balance statement and an account statement (`report`,
//! in PDF), a journal (`exportjournal`) and a spreadsheet (`exportsheet`).
//! Pure code, with unit tests.

use crate::format::iso_date;
use crate::model::{Month, Time};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ReportKind {
    Balances,
    Statement,
    Journal,
    Sheet,
}

impl ReportKind {
    /// The kinds, in the order of the toggle group of Reports
    pub const ALL: [ReportKind; 4] = [
        ReportKind::Balances,
        ReportKind::Statement,
        ReportKind::Journal,
        ReportKind::Sheet,
    ];

    /// The name of the kind, in the toggle group and the inspector
    pub fn title(self) -> &'static str {
        match self {
            ReportKind::Balances => "Balance statement",
            ReportKind::Statement => "Account statement",
            ReportKind::Journal => "Journal",
            ReportKind::Sheet => "Spreadsheet",
        }
    }

    /// What the file is, in the words of the manual
    pub fn about(self) -> &'static str {
        match self {
            ReportKind::Balances => {
                "A PDF of what the portfolio held at the end of a day, on each network, and what each of its addresses held."
            }
            ReportKind::Statement => {
                "A PDF of the transactions of a period, with the balance after each, between an opening and a closing balance."
            }
            ReportKind::Journal => {
                "The transactions of every wallet as entries of double-entry accounting, for ledger."
            }
            ReportKind::Sheet => {
                "Every listing of every wallet in a spreadsheet, a tab each, for LibreOffice or Excel."
            }
        }
    }

    /// A balance statement is for one day; an account statement for a
    /// period; the other two hold the whole wallet
    pub fn has_period(self) -> bool {
        self == ReportKind::Statement
    }

    /// A balance statement is for the end of one day
    pub fn has_date(self) -> bool {
        self == ReportKind::Balances
    }

    /// Only a PDF names who holds the wallets
    pub fn has_holder(self) -> bool {
        matches!(self, ReportKind::Balances | ReportKind::Statement)
    }
}

/// What a report is asked for, as the form of Reports gives it
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Request {
    pub kind: ReportKind,
    /// The first and the last day of the period; a balance statement is
    /// for the end of the last day
    pub from: Time,
    pub to: Time,
    pub tag: Option<String>,
    pub holder: String,
    /// The wallet and the portfolio a PDF reports on
    pub wallet: usize,
    pub portfolio: usize,
}

impl Request {
    /// The name of the file, from the kind and the days
    pub fn file(&self) -> String {
        match self.kind {
            ReportKind::Balances => format!("balances-{}.pdf", iso_date(self.to)),
            ReportKind::Statement => {
                format!(
                    "statement-{}-to-{}.pdf",
                    iso_date(self.from),
                    iso_date(self.to)
                )
            }
            ReportKind::Journal => "hw.ledger".into(),
            ReportKind::Sheet => "wallet.ods".into(),
        }
    }

    /// The command of hw that writes the file
    pub fn command(&self) -> String {
        let file = self.file();
        let mut words = match self.kind {
            ReportKind::Balances => vec![format!(
                "hw report {file} --balances --date {}",
                iso_date(self.to)
            )],
            ReportKind::Statement => vec![format!(
                "hw report {file} --transactions --from {} --to {}",
                iso_date(self.from),
                iso_date(self.to)
            )],
            ReportKind::Journal => vec![format!("hw exportjournal {file}")],
            ReportKind::Sheet => vec![format!("hw exportsheet {file}")],
        };
        if let Some(tag) = &self.tag {
            words.push(format!("--tag {}", quoted(tag)));
        }
        if self.kind.has_holder() {
            words.push(format!(
                "--wallet {} --portfolio {}",
                self.wallet, self.portfolio
            ));
            if !self.holder.trim().is_empty() {
                words.push(format!("--holder {}", quoted(self.holder.trim())));
            }
        }
        words.join(" ")
    }
}

/// A word for the shell: as it is when it is plain, else in double
/// quotes, with the signs the shell reads in them escaped
fn quoted(word: &str) -> String {
    let plain = |c: char| c.is_ascii_alphanumeric() || "-_.,/:@".contains(c);
    if !word.is_empty() && word.chars().all(plain) {
        return word.to_string();
    }
    let mut out = String::from("\"");
    for c in word.chars() {
        if "\"\\$`".contains(c) {
            out.push('\\');
        }
        out.push(c);
    }
    out.push('"');
    out
}

/// A period of the menu of Reports
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Preset {
    ThisMonth,
    LastMonth,
    ThisQuarter,
    ThisYear,
    LastYear,
}

impl Preset {
    /// The periods, in the order of their menu
    pub const ALL: [Preset; 5] = [
        Preset::ThisMonth,
        Preset::LastMonth,
        Preset::ThisQuarter,
        Preset::ThisYear,
        Preset::LastYear,
    ];

    /// The name of the period in its menu
    pub fn title(self) -> &'static str {
        match self {
            Preset::ThisMonth => "This month",
            Preset::LastMonth => "Last month",
            Preset::ThisQuarter => "This quarter",
            Preset::ThisYear => "This year",
            Preset::LastYear => "Last year",
        }
    }

    /// The first and the last day of the period, around `now`
    pub fn period(self, now: Time) -> (Time, Time) {
        let month = Month::of(now);
        let (first, months) = match self {
            Preset::ThisMonth => (month, 1),
            Preset::LastMonth => (month.previous(), 1),
            Preset::ThisQuarter => {
                let start = (month.month - 1) / 3 * 3 + 1;
                (
                    Month {
                        month: start,
                        ..month
                    },
                    3,
                )
            }
            Preset::ThisYear => (Month { month: 1, ..month }, 12),
            Preset::LastYear => (
                Month {
                    year: month.year - 1,
                    month: 1,
                },
                12,
            ),
        };
        let end = (0..months).fold(first, |m, _| m.next());
        (first.start(), Time(end.start().0 - 86_400))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn request(kind: ReportKind) -> Request {
        Request {
            kind,
            from: Time::at(2026, 12, 1, 0, 0),
            to: Time::at(2026, 12, 31, 0, 0),
            tag: None,
            holder: String::new(),
            wallet: 0,
            portfolio: 0,
        }
    }

    #[test]
    fn an_account_statement_is_for_a_period_of_one_portfolio() {
        assert_eq!(
            request(ReportKind::Statement).command(),
            "hw report statement-2026-12-01-to-2026-12-31.pdf --transactions \
             --from 2026-12-01 --to 2026-12-31 --wallet 0 --portfolio 0"
        );
    }

    #[test]
    fn a_balance_statement_is_for_the_end_of_its_last_day() {
        assert_eq!(
            request(ReportKind::Balances).command(),
            "hw report balances-2026-12-31.pdf --balances --date 2026-12-31 --wallet 0 --portfolio 0"
        );
    }

    #[test]
    fn a_holder_with_spaces_and_quotes_is_quoted_for_the_shell() {
        let mut request = request(ReportKind::Balances);
        request.holder = "Jane \"JD\" Doe".into();
        assert_eq!(
            request.command(),
            "hw report balances-2026-12-31.pdf --balances --date 2026-12-31 \
             --wallet 0 --portfolio 0 --holder \"Jane \\\"JD\\\" Doe\""
        );
    }

    #[test]
    fn a_journal_takes_a_tag_and_no_holder() {
        let mut request = request(ReportKind::Journal);
        request.tag = Some("rent".into());
        request.holder = "Jane Doe".into();
        assert_eq!(request.command(), "hw exportjournal hw.ledger --tag rent");
    }

    #[test]
    fn last_month_runs_from_its_first_day_to_its_last() {
        let now = Time::at(2026, 12, 22, 10, 42);
        assert_eq!(
            Preset::LastMonth.period(now),
            (Time::at(2026, 11, 1, 0, 0), Time::at(2026, 11, 30, 0, 0))
        );
    }

    #[test]
    fn the_fourth_quarter_runs_from_october_to_december() {
        let now = Time::at(2026, 12, 22, 10, 42);
        assert_eq!(
            Preset::ThisQuarter.period(now),
            (Time::at(2026, 10, 1, 0, 0), Time::at(2026, 12, 31, 0, 0))
        );
    }

    #[test]
    fn last_year_is_the_calendar_year_before() {
        let now = Time::at(2026, 12, 22, 10, 42);
        assert_eq!(
            Preset::LastYear.period(now),
            (Time::at(2025, 1, 1, 0, 0), Time::at(2025, 12, 31, 0, 0))
        );
    }
}
