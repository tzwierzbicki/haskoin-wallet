//! The form describes a single export. Only Preview starts hw. File
//! viewers read the result and Save As publishes that same file.

mod file;
mod filters;
mod preview;
mod sheet;

use super::{label, ledger::tag, wrapped};
use adw::prelude::*;
use gtk::{
    Orientation::{Horizontal, Vertical},
    glib,
};
use hw_client::{Day, Portfolio, PortfolioScope, Report, ReportFilter, TagUsage};
use std::rc::Rc;

#[derive(Clone, Copy, PartialEq)]
enum Kind {
    Balances,
    Statement,
    Journal,
    Sheet,
}

const FORMATS: [(Kind, &str); 4] = [
    (Kind::Balances, "Balances"),
    (Kind::Statement, "Transactions"),
    (Kind::Journal, "Journal"),
    (Kind::Sheet, "Spreadsheet"),
];

struct Request {
    title: &'static str,
    report: Report,
    filter: ReportFilter,
    summary: String,
}

pub struct Form {
    portfolio: Option<PortfolioScope>,
    formats: adw::ToggleGroup,
    title: gtk::Label,
    description: gtk::Label,
    from: adw::EntryRow,
    end: adw::EntryRow,
    holder: adw::EntryRow,
    tag: adw::ComboRow,
    indirect: adw::SwitchRow,
    summary: gtk::Label,
    preview: gtk::Button,
}

pub fn view(
    selected: Option<&Portfolio>,
    tags: &[TagUsage],
    previous: Option<Rc<Form>>,
) -> (gtk::Widget, Rc<Form>) {
    let portfolio = selected.map(PortfolioScope::from);
    // The wallet number is only used in the displayed summary.
    let identity = |scope: Option<PortfolioScope>| scope.map(|p| (p.fingerprint, p.portfolio));
    let same_portfolio = previous
        .as_ref()
        .is_some_and(|old| identity(old.portfolio) == identity(portfolio));
    let previous =
        previous.filter(|old| same_portfolio || matches!(old.kind(), Kind::Journal | Kind::Sheet));
    let formats = adw::ToggleGroup::builder().homogeneous(true).build();
    for (_, name) in FORMATS {
        formats.add(adw::Toggle::builder().label(name).build());
    }
    let old_filter = previous
        .as_ref()
        .and_then(|form| filters::selected(&form.tag));
    let form = Rc::new(Form {
        portfolio,
        formats,
        title: label("", "title-3"),
        description: wrapped("", "subtle"),
        from: adw::EntryRow::builder()
            .title("From  ·  YYYY-MM-DD")
            .build(),
        end: adw::EntryRow::new(),
        holder: adw::EntryRow::builder()
            .title("Holder  ·  Optional")
            .build(),
        tag: filters::picker(tags, old_filter),
        indirect: adw::SwitchRow::builder()
            .title("Match tagged addresses and contacts")
            .subtitle("Use their tags instead of transaction tags.")
            .build(),
        summary: wrapped("", "body"),
        preview: gtk::Button::builder()
            .label("Preview")
            .css_classes(["suggested-action", "pill"])
            .build(),
    });
    if let Some(old) = previous {
        form.formats.set_active(old.formats.active());
        if same_portfolio {
            form.from.set_text(&old.from.text());
            form.end.set_text(&old.end.text());
            form.holder.set_text(&old.holder.text());
        }
        form.indirect.set_active(old.indirect.is_active());
    }
    let page = form.layout();
    form.connect();
    form.refresh();
    (page, form)
}

impl Form {
    fn layout(&self) -> gtk::Widget {
        let page = gtk::Box::new(Vertical, 0);
        let heading = label("Reports", "title-1");
        heading.add_css_class("page-heading");
        page.append(&heading);
        let body = gtk::Box::new(Vertical, 20);
        body.add_css_class("report-form");
        body.append(&self.formats);
        let about = gtk::Box::new(Vertical, 6);
        about.append(&self.title);
        about.append(&self.description);
        body.append(&about);
        let group = adw::PreferencesGroup::new();
        group.add(&self.from);
        group.add(&self.end);
        group.add(&self.holder);
        group.add(&self.tag);
        group.add(&self.indirect);
        body.append(&group);
        let footer = gtk::Box::new(Horizontal, 18);
        self.summary.set_hexpand(true);
        footer.append(&self.summary);
        self.preview.set_valign(gtk::Align::Center);
        footer.append(&self.preview);
        body.append(&footer);
        let clamp = adw::Clamp::builder().maximum_size(740).child(&body).build();
        page.append(
            &gtk::ScrolledWindow::builder()
                .vexpand(true)
                .hscrollbar_policy(gtk::PolicyType::Never)
                .child(&clamp)
                .build(),
        );
        page.upcast()
    }

    fn connect(self: &Rc<Self>) {
        for (widget, property) in [
            (self.formats.upcast_ref::<gtk::Widget>(), "active"),
            (self.from.upcast_ref(), "text"),
            (self.end.upcast_ref(), "text"),
            (self.holder.upcast_ref(), "text"),
            (self.tag.upcast_ref(), "selected"),
            (self.indirect.upcast_ref(), "active"),
        ] {
            let form = Rc::downgrade(self);
            widget.connect_notify_local(Some(property), move |_, _| {
                if let Some(form) = form.upgrade() {
                    form.refresh();
                }
            });
        }
        let form = Rc::downgrade(self);
        self.preview.connect_clicked(move |button| {
            if let Some(form) = form.upgrade() {
                match form.request() {
                    Ok(request) => preview::open(button, request),
                    Err(_) => form.refresh(),
                }
            }
        });
    }

    fn kind(&self) -> Kind {
        FORMATS[self.formats.active() as usize].0
    }

    fn heading(&self) -> (&'static str, &'static str) {
        match self.kind() {
            Kind::Balances => (
                "Balance statement  ·  PDF",
                "Confirmed holdings by network and address. Enter a past date for the end of that day, or leave it blank for now.",
            ),
            Kind::Statement if self.tag.selected() == 0 => (
                "Account statement  ·  PDF",
                "Confirmed transactions and running balances.",
            ),
            Kind::Statement => (
                "Transaction statement  ·  PDF",
                "Matching confirmed transactions without balances.",
            ),
            Kind::Journal => (
                "Journal  ·  Ledger",
                "Double-entry accounting for all wallets, including unconfirmed transactions.",
            ),
            Kind::Sheet => (
                "Spreadsheet  ·  OpenDocument",
                "All wallets and the address book. The filter applies separately to each tab. The portfolios tab always lists every portfolio.",
            ),
        }
    }

    fn refresh(&self) {
        let kind = self.kind();
        let (title, description) = self.heading();
        self.title.set_text(title);
        if kind == Kind::Statement {
            self.description.set_text(&format!(
                "{description} Leave To blank for now or enter a completed day. Leave From blank to start on the first day of the month containing the end date."
            ));
        } else {
            self.description.set_text(description);
        }
        let pdf = matches!(kind, Kind::Balances | Kind::Statement);
        self.from.set_visible(kind == Kind::Statement);
        self.end.set_visible(pdf);
        self.end.set_title(if kind == Kind::Balances {
            "As of  ·  YYYY-MM-DD"
        } else {
            "To  ·  YYYY-MM-DD"
        });
        self.holder.set_visible(pdf);
        self.indirect.set_visible(
            matches!(kind, Kind::Statement | Kind::Journal)
                && filters::selected(&self.tag).is_some_and(|choice| {
                    choice.available && matches!(choice.filter, ReportFilter::Tag(_))
                }),
        );
        match self.request() {
            Ok(request) => {
                self.preview.set_sensitive(true);
                self.summary.remove_css_class("error");
                self.summary.set_markup(&request.summary);
            }
            Err(message) => {
                self.preview.set_sensitive(false);
                self.summary.add_css_class("error");
                self.summary.set_text(message);
            }
        }
    }

    fn pdf(&self, kind: Kind) -> Result<Report, &'static str> {
        let portfolio = self
            .portfolio
            .ok_or("Select a portfolio to preview a PDF.")?;
        let holder = self.holder.text().trim().to_owned();
        let today = glib::DateTime::now_local()
            .and_then(|d| d.format("%Y-%m-%d"))
            .ok()
            .and_then(|text| text.parse().ok())
            .ok_or("Could not read the local date.")?;
        let to = date(&self.end.text())?;
        if to.is_some_and(|day| day >= today) {
            return Err("Choose a completed day or leave the end date blank for now.");
        }
        Ok(if kind == Kind::Balances {
            Report::Balances {
                portfolio,
                date: to,
                holder,
            }
        } else {
            let from = date(&self.from.text())?;
            if from.is_some_and(|day| day > to.unwrap_or(today)) {
                return Err("The first day must be on or before the end of the period.");
            }
            Report::Statement {
                portfolio,
                from,
                to,
                holder,
            }
        })
    }

    fn request(&self) -> Result<Request, &'static str> {
        let kind = self.kind();
        let report = match kind {
            Kind::Journal => Report::Journal,
            Kind::Sheet => Report::Sheet,
            _ => self.pdf(kind)?,
        };
        let choice = filters::selected(&self.tag)
            .filter(|choice| choice.available)
            .ok_or("The selected tag is no longer available. Choose a filter.")?;
        let mut filter = choice.filter;
        if self.indirect.is_active()
            && let ReportFilter::Tag(name) = &filter
        {
            let indirect = ReportFilter::AddressTag(name.clone());
            if report.supports_filter(&indirect) {
                filter = indirect;
            }
        }
        let named = |text: &str, name: &str| {
            let name = tag::name(&format!("“{name}”"), choice.color.as_deref());
            format!("{text} {name}")
        };
        let scope = match &filter {
            ReportFilter::All => "No tag filter".into(),
            ReportFilter::Untagged => "Untagged".into(),
            ReportFilter::Tag(name) => {
                let what = match kind {
                    Kind::Balances => "Address tag",
                    Kind::Sheet => "Tag per tab",
                    _ => "Transaction tag",
                };
                named(what, name)
            }
            ReportFilter::AddressTag(name) => named("Address or contact tag", name),
        };
        let summary = format!("{}\n{scope}", period(&report));
        Ok(Request {
            title: self.heading().0,
            report,
            filter,
            summary,
        })
    }
}

fn date(text: &str) -> Result<Option<Day>, &'static str> {
    let value = text.trim();
    if value.is_empty() {
        return Ok(None);
    }
    value
        .parse()
        .map(Some)
        .map_err(|_| "Enter a valid date in YYYY-MM-DD format.")
}

fn period(report: &Report) -> String {
    let (p, when) = match report {
        Report::Balances {
            portfolio, date, ..
        } => (
            portfolio,
            date.map_or("Now".to_string(), |d| format!("End of {d}")),
        ),
        Report::Statement {
            portfolio,
            from,
            to,
            ..
        } => {
            let start = from.map_or("Start of month".to_string(), |d| d.to_string());
            let end = to.map_or("now".to_string(), |d| format!("end of {d}"));
            (portfolio, format!("{start} to {end}"))
        }
        _ => return "All wallets and portfolios  ·  All dates".into(),
    };
    format!("wallet{}  ·  portfolio{}  ·  {when}", p.wallet, p.portfolio)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_support::{directory_portfolio, sync::wait_for, tags, widgets};

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn a_tagged_balance_statement_names_the_selected_wallet_portfolio_and_day() {
        let (_, form) = view(Some(&directory_portfolio()), &tags(), None);
        form.tag.set_selected(2);
        form.end.set_text("2024-02-29");
        form.holder.set_text("Alex");
        let request = form.request().unwrap();
        assert_eq!(
            request.summary,
            "wallet1  ·  portfolio2  ·  End of 2024-02-29\nAddress tag “sales”"
        );
        assert_eq!(
            request.report,
            Report::Balances {
                portfolio: PortfolioScope {
                    fingerprint: 0xbc560f95,
                    wallet: 1,
                    portfolio: 2,
                },
                date: Some("2024-02-29".parse().unwrap()),
                holder: "Alex".into(),
            }
        );
        assert_eq!(request.filter, ReportFilter::Tag("sales".into()));
    }

    // Show the tag's colour in the closed filter, the popup and the summary,
    // while search and the export still use the literal name.
    #[gtk::test]
    #[ignore = "requires an isolated display"]
    async fn a_report_filter_displays_its_colour_and_keeps_the_literal_tag() {
        let mut tags = tags();
        tags[0].name = "sales <R&D>".into();
        tags[0].color = Some("blue".into());
        let (page, form) = view(Some(&directory_portfolio()), &tags, None);
        form.tag.set_selected(2);
        form.end.set_text("2024-02-29");
        let window = gtk::Window::builder()
            .child(&page)
            .default_width(680)
            .default_height(600)
            .build();
        window.present();
        let marker = r##"Tag  ·  <span foreground="#4784da">●</span> sales &lt;R&amp;D&gt;"##;
        wait_for(|| {
            widgets::<gtk::Label>(&form.tag)
                .iter()
                .any(|label| label.is_mapped() && label.label() == marker)
        })
        .await;
        let popup = &widgets::<gtk::Popover>(&form.tag)[0];
        popup.popup();
        wait_for(|| {
            widgets::<gtk::Label>(popup)
                .iter()
                .any(|label| label.is_mapped() && label.label() == marker)
        })
        .await;
        assert_eq!(
            form.tag
                .expression()
                .unwrap()
                .evaluate_as::<String, _>(form.tag.selected_item().as_ref())
                .as_deref(),
            Some("Tag  ·  sales <R&D>")
        );
        assert_eq!(
            form.summary.label(),
            concat!(
                "wallet1  ·  portfolio2  ·  End of 2024-02-29\n",
                r##"Address tag <span foreground="#4784da">●</span> “sales &lt;R&amp;D&gt;”"##
            )
        );
        assert_eq!(
            form.request().unwrap().filter,
            ReportFilter::Tag("sales <R&D>".into())
        );
        window.destroy();
    }

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn a_different_fingerprint_starts_a_new_pdf_form_even_with_the_same_wallet_number() {
        let tags = tags();
        let (_, original) = view(Some(&directory_portfolio()), &tags, None);
        original.formats.set_active(1);
        original.end.set_text("2024-02-29");
        original.holder.set_text("Alex");
        original.tag.set_selected(2);
        let preview = original.request().unwrap();
        let replacement = Portfolio {
            fingerprint: 0x12345678,
            ..directory_portfolio()
        };
        let (_, form) = view(Some(&replacement), &tags, Some(original));
        assert_eq!(
            preview.report,
            Report::Statement {
                portfolio: PortfolioScope {
                    fingerprint: 0xbc560f95,
                    wallet: 1,
                    portfolio: 2,
                },
                from: None,
                to: Some("2024-02-29".parse().unwrap()),
                holder: "Alex".into(),
            }
        );
        let request = form.request().unwrap();
        assert_eq!(
            request.report,
            Report::Balances {
                portfolio: PortfolioScope {
                    fingerprint: 0x12345678,
                    wallet: 1,
                    portfolio: 2,
                },
                date: None,
                holder: String::new(),
            }
        );
        assert_eq!(request.filter, ReportFilter::All);
    }

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn a_pdf_needs_a_portfolio_selected_in_the_app() {
        let (_, form) = view(None, &tags(), None);
        assert!(!form.preview.is_sensitive());
        assert_eq!(form.summary.text(), "Select a portfolio to preview a PDF.");
    }

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn only_an_unfiltered_account_statement_includes_running_balances() {
        let (_, form) = view(Some(&directory_portfolio()), &tags(), None);
        form.formats.set_active(1);
        for (tag, indirect) in [(1, false), (2, false), (2, true)] {
            form.tag.set_selected(tag);
            form.indirect.set_active(indirect);
            assert_eq!(form.title.text(), "Transaction statement  ·  PDF");
            assert_eq!(
                form.request().unwrap().title,
                "Transaction statement  ·  PDF"
            );
            assert!(form.description.text().contains("without balances"));
        }
        form.tag.set_selected(0);
        assert_eq!(form.title.text(), "Account statement  ·  PDF");
        assert_eq!(form.request().unwrap().title, "Account statement  ·  PDF");
        assert!(form.description.text().contains("running balances"));
    }

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn an_invalid_or_future_day_disables_preview_until_corrected() {
        let (_, form) = view(Some(&directory_portfolio()), &tags(), None);
        for date in ["2023-02-29", "2024-2-04", "9999-12-31"] {
            form.end.set_text(date);
            assert!(!form.preview.is_sensitive(), "{date}");
        }
        form.end.set_text("");
        assert!(form.preview.is_sensitive());
    }

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn a_period_accepts_one_day_and_rejects_reversed_dates() {
        let (_, form) = view(Some(&directory_portfolio()), &tags(), None);
        form.formats.set_active(1);
        form.from.set_text("2024-03-01");
        form.end.set_text("2024-02-29");
        assert!(!form.preview.is_sensitive());
        form.end.set_text("2024-03-01");
        assert!(form.preview.is_sensitive());
        assert_eq!(
            form.summary.text(),
            "wallet1  ·  portfolio2  ·  2024-03-01 to end of 2024-03-01\nNo tag filter"
        );
    }

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn a_missing_tag_on_refresh_requires_an_explicit_new_selection() {
        let mut tags = tags();
        let active = directory_portfolio();
        let (_, form) = view(Some(&active), &tags, None);
        form.tag.set_selected(2);
        tags.remove(0);
        let (_, updated) = view(Some(&active), &tags, Some(form));
        assert!(!updated.preview.is_sensitive());
        updated.tag.set_selected(2);
        assert_eq!(
            updated.request().unwrap().filter,
            ReportFilter::Tag("utilities".into())
        );
    }

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn the_global_exports_ignore_pdf_dates_and_use_only_supported_tag_filters() {
        let tags = tags();
        let (_, form) = view(None, &tags, None);
        form.tag.set_selected(2);
        form.formats.set_active(2);
        form.indirect.set_active(true);
        let (_, form) = view(Some(&directory_portfolio()), &tags, Some(form));
        form.end.set_text("invalid");
        let journal = form.request().unwrap();
        assert_eq!(journal.report, Report::Journal);
        assert_eq!(journal.filter, ReportFilter::AddressTag("sales".into()));
        assert_eq!(
            journal.summary,
            "All wallets and portfolios  ·  All dates\nAddress or contact tag “sales”"
        );
        form.formats.set_active(3);
        let sheet = form.request().unwrap();
        assert_eq!(sheet.report, Report::Sheet);
        assert_eq!(sheet.filter, ReportFilter::Tag("sales".into()));
        assert!(!form.indirect.is_visible());
    }
}
