//! Reports: the files hw writes for an accountant. A toggle group chooses
//! the kind; a form below gives its period or its day, its tag and its
//! holder, and shows the command of hw that writes it. The inspector shows
//! what the file will hold, then Save….

use std::rc::{Rc, Weak};

use adw::prelude::*;

use super::widgets::{
    button, choice, copy_button, form, hbox, inspector_head, inspector_part, label, markup,
    mono_label, scrolled_page, section, vbox,
};
use super::{App, View};
use crate::figures::{self, Period};
use crate::format;
use crate::model::{Network, Time};
use crate::report::{Preset, ReportKind, Request};

struct Form {
    app: Weak<App>,
    me: Weak<Form>,
    kinds: adw::ToggleGroup,
    about: gtk::Label,
    preset: gtk::DropDown,
    from: gtk::Entry,
    to: gtk::Entry,
    date: gtk::Entry,
    tag: gtk::DropDown,
    tag_names: Vec<String>,
    holder: gtk::Entry,
    command: gtk::Label,
    /// The period and the day, each a row of the form shown for the kinds
    /// it fits
    period: gtk::Box,
    day: gtk::Box,
}

/// The page Reports
pub fn page(app: &Rc<App>) -> View {
    let form = Form::new(app);
    let sections = [form.kind_choice(), form.fields(), form.command_section()];
    let mut view = View::new(&scrolled_page(&sections), "Reports");
    view.inspect = Box::new(move || form.show_contents());
    view
}

impl Form {
    fn new(app: &Rc<App>) -> Rc<Form> {
        let now = app.data().now;
        let (from, to) = Preset::ThisMonth.period(now);
        let (_, last) = Preset::LastMonth.period(now);
        let entry = |time: Time| {
            gtk::Entry::builder()
                .text(format::iso_date(time))
                .width_chars(11)
                .max_width_chars(11)
                .css_classes(["numeric"])
                .build()
        };
        let tag_names: Vec<String> = app.data().tags.iter().map(|t| t.name.clone()).collect();
        let tag = choice("Any tag", &tag_names);
        let presets: Vec<&str> = Preset::ALL.iter().map(|p| p.title()).collect();
        let (preset, from, to, date) = (
            gtk::DropDown::from_strings(&presets),
            entry(from),
            entry(to),
            entry(last),
        );
        let period = hbox(10);
        period.append(&preset);
        period.append(&label("from", &["dim-label"]));
        period.append(&from);
        period.append(&label("to", &["dim-label"]));
        period.append(&to);
        let day = hbox(10);
        day.append(&date);
        day.append(&label("at the end of the day", &["dim-label"]));
        let form = Rc::new_cyclic(|me| Form {
            app: Rc::downgrade(app),
            me: me.clone(),
            kinds: adw::ToggleGroup::new(),
            about: label("", &["dim-label"]),
            preset,
            from,
            to,
            date,
            tag,
            tag_names,
            holder: gtk::Entry::builder()
                .placeholder_text("The name on the statement")
                .hexpand(true)
                .build(),
            command: mono_label(""),
            period,
            day,
        });
        form.connect();
        form
    }

    /// Run `f` on the form from a signal, while the form is alive
    fn on(&self, f: impl Fn(&Rc<Form>) + 'static) -> impl Fn() + 'static {
        let me = self.me.clone();
        move || {
            if let Some(form) = me.upgrade() {
                f(&form);
            }
        }
    }

    fn connect(&self) {
        for kind in ReportKind::ALL {
            self.kinds
                .add(adw::Toggle::builder().label(kind.title()).build());
        }
        self.kinds.set_active(1);
        let changed = self.on(|form| form.changed());
        self.kinds.connect_active_notify(move |_| changed());
        let chosen = self.on(|form| form.preset_chosen());
        self.preset.connect_selected_notify(move |_| chosen());
        for entry in [&self.from, &self.to, &self.date, &self.holder] {
            let changed = self.on(|form| form.changed());
            entry.connect_changed(move |_| changed());
        }
        let changed = self.on(|form| form.changed());
        self.tag.connect_selected_notify(move |_| changed());
    }

    fn kind(&self) -> ReportKind {
        ReportKind::ALL[(self.kinds.active() as usize).min(3)]
    }

    fn kind_choice(&self) -> gtk::Widget {
        let choice = vbox(10);
        choice.add_css_class("report-kind");
        self.kinds.set_halign(gtk::Align::Start);
        choice.append(&self.kinds);
        self.about.set_wrap(true);
        self.about.set_xalign(0.0);
        choice.append(&self.about);
        section("Report", None, &choice)
    }

    /// The fields of the form, each shown for the kinds it fits
    fn fields(&self) -> gtk::Widget {
        self.tag.set_halign(gtk::Align::Start);
        let grid = form(&[
            ("Period", self.period.clone().upcast()),
            ("Date", self.day.clone().upcast()),
            ("Tag", self.tag.clone().upcast()),
            ("Holder", self.holder.clone().upcast()),
        ]);
        section("Options", None, &grid)
    }

    fn command_section(&self) -> gtk::Widget {
        let line = hbox(8);
        self.command.set_hexpand(true);
        // A command breaks between its words
        self.command.set_wrap_mode(gtk::pango::WrapMode::WordChar);
        self.command.add_css_class("command");
        line.append(&self.command);
        let app = self.app.upgrade().expect("the app outlives its pages");
        let copy = copy_button(&app, "", "command");
        // The copy button copies the command of the moment
        let command = self.command.downgrade();
        copy.connect_clicked(move |button| {
            if let Some(command) = command.upgrade() {
                button.clipboard().set_text(&command.text());
            }
        });
        copy.set_valign(gtk::Align::Start);
        line.append(&copy);
        let note = label(
            "The command of hw that writes this file. The app runs it when you save.",
            &["caption", "dim-label"],
        );
        let content = vbox(8);
        content.append(&line);
        content.append(&note);
        self.changed();
        section("Command", None, &content)
    }

    fn preset_chosen(&self) {
        let Some(app) = self.app.upgrade() else {
            return;
        };
        let preset = Preset::ALL[(self.preset.selected() as usize).min(4)];
        let (from, to) = preset.period(app.data().now);
        self.from.set_text(&format::iso_date(from));
        self.to.set_text(&format::iso_date(to));
    }

    /// The request the form gives, if its dates read
    fn request(&self) -> Option<Request> {
        let app = self.app.upgrade()?;
        let kind = self.kind();
        let (from, to) = if kind.has_date() {
            let day = format::parse_date(&self.date.text())?;
            (day, day)
        } else {
            (
                format::parse_date(&self.from.text())?,
                format::parse_date(&self.to.text())?,
            )
        };
        let tag = (self.tag.selected() as usize)
            .checked_sub(1)
            .and_then(|i| self.tag_names.get(i).cloned());
        let active = app.active();
        Some(Request {
            kind,
            from,
            to,
            tag,
            holder: self.holder.text().to_string(),
            wallet: active.wallet,
            portfolio: active.portfolio,
        })
    }

    fn changed(&self) {
        let kind = self.kind();
        self.about.set_text(kind.about());
        self.period.set_visible(kind.has_period());
        self.day.set_visible(kind.has_date());
        self.holder.set_visible(kind.has_holder());
        match self.request() {
            Some(request) => self.command.set_text(&request.command()),
            None => self
                .command
                .set_text("A date reads as YYYY-MM-DD, as 2026-12-31."),
        }
        self.show_contents();
    }

    /// What the file will hold, in the inspector
    fn show_contents(&self) {
        let Some(app) = self.app.upgrade() else {
            return;
        };
        app.set_selected_tx(None);
        let body = vbox(0);
        let request = self.request();
        let save = button("Save…", &["suggested-action"]);
        save.set_sensitive(request.is_some());
        let Some(request) = request else {
            body.append(&label("The dates of the form do not read.", &["dim-label"]));
            app.show_details("Contents", &body, &[save]);
            return;
        };
        // The name of the file wraps, so that it does not widen the inspector
        let line = mono_label(&request.file());
        line.add_css_class("dim-label");
        body.append(&inspector_head(request.kind.title(), &line));
        let networks = app.portfolio().networks.clone();
        match request.kind {
            ReportKind::Statement => {
                for network in networks {
                    let period = self.period(&app, &request, network);
                    body.append(&inspector_part(network.chain(), &statement(&app, period)));
                }
            }
            ReportKind::Balances => {
                for network in networks {
                    let (name, held) = self.holdings(&app, &request, network);
                    let grid = invoice(&[(&name, format::figure_markup(held, app.unit()), true)]);
                    body.append(&inspector_part(network.chain(), &grid));
                }
            }
            ReportKind::Journal | ReportKind::Sheet => {
                body.append(&inspector_part("Every wallet", &whole_wallet(&app)));
            }
        }
        let weak = Rc::downgrade(&app);
        let command = request.command();
        save.connect_clicked(move |_| {
            if let Some(app) = weak.upgrade() {
                app.toast(&format!(
                    "The prototype writes no file: hw would run {command}"
                ));
            }
        });
        app.show_details("Contents", &body, &[save]);
    }

    /// What a balance statement holds on a network: the balance of the
    /// portfolio at the end of its day, or with a tag, of the addresses
    /// that have it
    fn holdings(&self, app: &App, request: &Request, network: Network) -> (String, u64) {
        let end = request.to.end_of_day();
        match &request.tag {
            Some(tag) => (
                format!("Addresses tagged {tag}"),
                figures::tagged_holdings(&app.portfolio(), network, end, tag),
            ),
            None => ("Balance".into(), self.period(app, request, network).closing),
        }
    }

    /// The figures of an account statement on a network
    fn period(&self, app: &App, request: &Request, network: Network) -> Period {
        let data = app.data();
        let portfolio = app.portfolio();
        let end = request.to.end_of_day();
        figures::period(
            &data,
            &portfolio,
            network,
            (request.from, end),
            request.tag.as_deref(),
        )
    }
}

/// The opening balance, what moved, and the closing balance
fn statement(app: &App, period: Period) -> gtk::Grid {
    let unit = app.unit();
    let figure = |sat| format::figure_markup(sat, unit);
    invoice(&[
        ("Opening balance", figure(period.opening), false),
        ("Incoming", figure(period.flows.incoming), false),
        (
            "Outgoing, fees included",
            figure(period.flows.outgoing),
            false,
        ),
        ("Closing balance", figure(period.closing), true),
        ("Fees", figure(period.flows.fees), false),
        ("Transactions", period.flows.transactions.to_string(), false),
    ])
}

/// Lines of a name and a figure, the totals stronger
fn invoice(lines: &[(&str, String, bool)]) -> gtk::Grid {
    let grid = gtk::Grid::builder()
        .column_spacing(12)
        .row_spacing(8)
        .build();
    grid.add_css_class("invoice");
    for (row, (name, value, total)) in lines.iter().enumerate() {
        let classes: &[&str] = if *total { &["total"] } else { &[] };
        let name = label(name, classes);
        let value = markup(value, &["numeric"]);
        value.set_xalign(1.0);
        value.set_hexpand(true);
        if *total {
            value.add_css_class("total");
        }
        grid.attach(&name, 0, row as i32, 1, 1);
        grid.attach(&value, 1, row as i32, 1, 1);
    }
    grid
}

/// What the journal and the spreadsheet hold: every portfolio of every
/// wallet
fn whole_wallet(app: &App) -> gtk::Grid {
    let data = app.data();
    let portfolios: Vec<_> = data.wallets.iter().flat_map(|w| &w.portfolios).collect();
    let transactions: usize = portfolios.iter().map(|p| p.transactions.len()).sum();
    let count = |n: usize| n.to_string();
    invoice(&[
        ("Wallets", count(data.wallets.len()), false),
        ("Portfolios", count(portfolios.len()), false),
        ("Transactions", count(transactions), false),
        ("Contacts", count(data.contacts.len()), false),
    ])
}
