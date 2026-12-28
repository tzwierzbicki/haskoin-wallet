//! Show the latest work for each portfolio, and ask before extending a scan.
//! Counts describe one step, never the completion of the whole sync.

use std::{cell::Cell, rc::Rc};

use adw::prelude::*;
use gtk::Orientation::{Horizontal, Vertical};
use hw_client::{PortfolioRef, Progress, ScanQuestion, SyncStep};

use crate::{format::network_name, screens::wrapped};

pub(crate) struct ProgressView {
    pub widget: gtk::ScrolledWindow,
    heading: gtk::Box,
    status: gtk::Label,
    spinner: gtk::Spinner,
    questions: gtk::Box,
    notices: gtk::Box,
    progress: gtk::Box,
    rows: Vec<ProgressRow>,
    question: Option<(gtk::Box, Rc<Cell<bool>>)>,
    stopping: bool,
}

struct ProgressRow {
    network: String,
    scope: Option<PortfolioRef>,
    widget: gtk::Box,
    step: gtk::Label,
    count: gtk::Label,
}

impl ProgressView {
    pub fn new() -> Self {
        let body = gtk::Box::new(Vertical, 18);
        body.set_margin_top(18);
        body.set_margin_bottom(18);
        body.set_margin_start(18);
        body.set_margin_end(18);
        let heading = gtk::Box::new(Horizontal, 10);
        let spinner = gtk::Spinner::builder().spinning(true).build();
        heading.append(&spinner);
        let status = wrapped("Sync in progress", "heading");
        heading.append(&status);
        body.append(&heading);
        let questions = gtk::Box::new(Vertical, 0);
        let notices = gtk::Box::new(Vertical, 10);
        let progress = gtk::Box::new(Vertical, 14);
        questions.set_visible(false);
        body.append(&questions);
        body.append(&notices);
        body.append(&progress);
        let widget = gtk::ScrolledWindow::builder()
            .focusable(true)
            .hscrollbar_policy(gtk::PolicyType::Never)
            .propagate_natural_height(true)
            .max_content_height(420)
            .child(&body)
            .build();
        Self {
            widget,
            heading,
            status,
            spinner,
            questions,
            notices,
            progress,
            rows: Vec::new(),
            question: None,
            stopping: false,
        }
    }

    pub fn update(&mut self, progress: Progress) {
        if self.stopping {
            return;
        }
        // A health check has no portfolio. Once the server starts work on a
        // portfolio, its current step replaces that preliminary row.
        if progress.scope.is_some() {
            self.rows.retain(|row| {
                let keep = row.network != progress.network || row.scope.is_some();
                if !keep {
                    self.progress.remove(&row.widget);
                }
                keep
            });
        }
        let index = self
            .rows
            .iter()
            .position(|row| row.network == progress.network && row.scope == progress.scope);
        let row = match index {
            Some(index) => &self.rows[index],
            None => {
                let row = ProgressRow::new(&progress);
                self.progress.append(&row.widget);
                self.rows.push(row);
                self.rows.last().unwrap()
            }
        };
        let (step, count, _) = step_text(&progress.step);
        row.step.set_text(step);
        row.count.set_text(&count);
        row.count.set_visible(!count.is_empty());
    }

    pub fn notice(&mut self, text: &str) {
        let notice = wrapped(text, "notice");
        notice.set_selectable(true);
        self.notices.append(&notice);
    }

    fn show_question(&self, asking: bool) {
        self.questions.set_visible(asking);
        self.heading.set_visible(!asking);
        self.progress.set_visible(!asking);
        self.notices.set_visible(!asking);
    }

    pub fn ask(&mut self, question: &ScanQuestion, respond: impl Fn(bool) + 'static) {
        self.answered();
        if self.stopping {
            return;
        }
        self.spinner.stop();
        self.show_question(true);
        // A throttled found event can lag behind this authoritative count.
        self.update(Progress {
            network: question.network.clone(),
            scope: Some(PortfolioRef {
                wallet: question.wallet,
                portfolio: question.portfolio,
            }),
            step: SyncStep::LookingForAddresses {
                found: question.discovered,
            },
        });
        let body = gtk::Box::new(Vertical, 10);
        body.append(&wrapped("Address scan limit", "title-3"));
        body.append(&wrapped(
            &format!(
                "{}  ·  wallet{}  ·  portfolio{}",
                network_name(&question.network),
                question.wallet,
                question.portfolio
            ),
            "heading",
        ));
        body.append(&wrapped(
            &format!(
                "{} {}  ·  {} chain",
                question.account_type,
                question.derivation,
                if question.internal {
                    "Change"
                } else {
                    "Receiving"
                }
            ),
            "subtle",
        ));
        body.append(&wrapped(
            &format!("Addresses discovered · {}", question.discovered),
            "heading",
        ));
        for text in &question.context {
            let context = wrapped(text, "body");
            context.set_selectable(true);
            body.append(&context);
        }
        body.append(&wrapped(&question.question, "heading"));
        let actions = gtk::Box::new(Horizontal, 10);
        let no = gtk::Button::with_label("No");
        let yes = gtk::Button::with_label("Yes");
        no.set_receives_default(false);
        yes.set_receives_default(false);
        actions.append(&no);
        actions.append(&yes);
        body.append(&actions);
        let sent = Rc::new(Cell::new(false));
        let respond = Rc::new(respond);
        for (button, answer) in [(&no, false), (&yes, true)] {
            let sent = sent.clone();
            let respond = respond.clone();
            let no = no.downgrade();
            let yes = yes.downgrade();
            button.connect_clicked(move |_| {
                if sent.replace(true) {
                    return;
                }
                if let Some(no) = no.upgrade() {
                    no.set_sensitive(false);
                }
                if let Some(yes) = yes.upgrade() {
                    yes.set_sensitive(false);
                }
                respond(answer);
            });
        }
        self.questions.append(&body);
        self.question = Some((body, sent));
        self.widget.vadjustment().set_value(0.0);
        // Focus inert content, so Enter alone cannot consent or decline.
        self.widget.grab_focus();
    }

    pub fn answered(&mut self) {
        if let Some((body, sent)) = self.question.take() {
            sent.set(true);
            self.questions.remove(&body);
            self.spinner.start();
            self.show_question(false);
        }
    }

    pub fn stopping(&mut self) {
        self.stopping = true;
        self.answered();
        self.spinner.stop();
        self.status.set_text("Stopping sync…");
    }
}

impl ProgressRow {
    fn new(progress: &Progress) -> Self {
        let widget = gtk::Box::new(Vertical, 4);
        let title = match progress.scope {
            Some(scope) => format!(
                "{}  ·  wallet{}  ·  portfolio{}",
                network_name(&progress.network),
                scope.wallet,
                scope.portfolio
            ),
            None => network_name(&progress.network).to_owned(),
        };
        widget.append(&wrapped(&title, "heading"));
        let step = wrapped("", "body");
        let count = wrapped("", "subtle");
        widget.append(&step);
        widget.append(&count);
        Self {
            network: progress.network.clone(),
            scope: progress.scope,
            widget,
            step,
            count,
        }
    }
}

/// A bar tracks a single counted task, which can start over for another batch.
pub(super) fn step_text(step: &SyncStep) -> (&'static str, String, Option<f64>) {
    let counted = |name, done: u64, total: u64, (one, many)| {
        let unit = if total == 1 { one } else { many };
        (
            name,
            format!("{done} of {total} {unit}"),
            Some(done as f64 / total as f64),
        )
    };
    match *step {
        SyncStep::CheckingHealth => ("Checking server health", String::new(), None),
        SyncStep::CheckingStore => ("Checking the chain", String::new(), None),
        SyncStep::LookingForAddresses { found } => {
            ("Looking for used addresses", format!("{found} found"), None)
        }
        SyncStep::ReadingBalances { done, total } => {
            counted("Reading balances", done, total, ("address", "addresses"))
        }
        SyncStep::ListingTransactions { done, total } => counted(
            "Listing transactions",
            done,
            total,
            ("address", "addresses"),
        ),
        SyncStep::FetchingTransactions { done, total } => counted(
            "Fetching transactions",
            done,
            total,
            ("transaction", "transactions"),
        ),
        SyncStep::ReadingCoins { done, total } => {
            counted("Reading coins", done, total, ("address", "addresses"))
        }
        SyncStep::FetchingRawTransactions { done, total } => counted(
            "Fetching raw transactions",
            done,
            total,
            ("transaction", "transactions"),
        ),
        SyncStep::SendingAgain => ("Sending a payment again", String::new(), None),
    }
}

#[cfg(test)]
mod tests;
