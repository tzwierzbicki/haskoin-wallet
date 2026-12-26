//! Reports: the files hw writes for an accountant. A toggle group chooses
//! the kind; a form below gives its period or its day, its tag and its
//! holder, and shows the command of hw that writes it. The inspector shows
//! what the file will hold, then Save….

use std::rc::{Rc, Weak};

use adw::prelude::*;

use super::widgets::{
    button, choice, form, hbox, inspector_head, inspector_part, label, markup, mono_label,
    scrolled_page, section, vbox,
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
    copy: gtk::Button,
    date_error: gtk::Label,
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
    let update = form.clone();
    view.inspect = Box::new(move || form.show_contents());
    view.update = Some(Box::new(move || update.show_contents()));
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
                .width_chars(12)
                .max_width_chars(12)
                .placeholder_text("YYYY-MM-DD")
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
        preset.set_halign(gtk::Align::Start);
        let period = vbox(10);
        period.append(&preset);
        let dates = hbox(12);
        dates.append(&date_field("Start date", &from));
        dates.append(&date_field("End date", &to));
        period.append(&dates);
        let day = hbox(10);
        day.append(&date);
        let end_of_day = label("Balance at the end of this day", &["dim-label"]);
        end_of_day.set_wrap(true);
        day.append(&end_of_day);
        let date_error = label("", &["waiting"]);
        date_error.set_wrap(true);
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
            copy: gtk::Button::builder()
                .child(
                    &adw::ButtonContent::builder()
                        .icon_name("edit-copy-symbolic")
                        .label("Copy Command")
                        .build(),
                )
                .halign(gtk::Align::Start)
                .build(),
            date_error,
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
        let command = self.command.downgrade();
        let app = self.app.clone();
        self.copy.connect_clicked(move |button| {
            if let (Some(command), Some(app)) = (command.upgrade(), app.upgrade()) {
                button.clipboard().set_text(&command.text());
                app.toast("Command copied");
            }
        });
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
        section("Report type", None, &choice)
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
        let content = vbox(8);
        content.append(&grid);
        content.append(&self.date_error);
        section("Report options", None, &content)
    }

    fn command_section(&self) -> gtk::Widget {
        self.command.add_css_class("command");
        let content = vbox(10);
        content.append(&self.command);
        content.append(&self.copy);
        self.changed();
        section("Export command", None, &content)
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
    fn request(&self, app: &App) -> Result<Request, &'static str> {
        let kind = self.kind();
        let parse = |entry: &gtk::Entry| {
            format::parse_date(&entry.text()).ok_or("Enter dates in YYYY-MM-DD format.")
        };
        let (from, to) = if kind.has_date() {
            let day = parse(&self.date)?;
            (day, day)
        } else if kind.has_period() {
            let (from, to) = (parse(&self.from)?, parse(&self.to)?);
            if from > to {
                return Err("The end date must be on or after the start date.");
            }
            (from, to)
        } else {
            let today = app.data().now;
            (today, today)
        };
        let tag = (self.tag.selected() as usize)
            .checked_sub(1)
            .and_then(|i| self.tag_names.get(i).cloned());
        let active = app.active();
        Ok(Request {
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
        self.show_contents();
    }

    /// What the file will hold, in the inspector
    fn show_contents(&self) {
        let Some(app) = self.app.upgrade() else {
            return;
        };
        app.set_selected_tx(None);
        let body = vbox(0);
        let request = self.request(&app);
        self.command
            .set_text(&request.as_ref().map(Request::command).unwrap_or_default());
        self.command.set_visible(request.is_ok());
        self.copy.set_sensitive(request.is_ok());
        self.date_error.set_visible(request.is_err());
        if let Err(message) = request {
            self.date_error.set_text(message);
        }
        let save = button("Save…", &["suggested-action"]);
        save.set_sensitive(request.is_ok());
        let Ok(request) = request else {
            let note = label(&self.date_error.text(), &["dim-label"]);
            note.set_wrap(true);
            body.append(&inspector_head("Check the report dates", &note));
            app.show_details("Report Preview", &body, &[save]);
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
                    body.append(&inspector_part(
                        &network_heading(&app, network),
                        &statement(&app, period),
                    ));
                }
            }
            ReportKind::Balances => {
                for network in networks {
                    let (name, held) = self.holdings(&app, &request, network);
                    let grid = invoice(&[(&name, format::figure_markup(held, app.unit()), true)]);
                    body.append(&inspector_part(&network_heading(&app, network), &grid));
                }
            }
            ReportKind::Journal | ReportKind::Sheet => {
                body.append(&inspector_part("All wallets", &whole_wallet(&app)));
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
        app.show_details("Report Preview", &body, &[save]);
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

/// A date entry with a persistent field name.
fn date_field(name: &str, entry: &gtk::Entry) -> gtk::Box {
    let field = vbox(4);
    let name = label(name, &["caption-heading", "dim-label"]);
    name.set_mnemonic_widget(Some(entry));
    field.append(&name);
    field.append(entry);
    field
}

/// Name the unit for each network's figures.
fn network_heading(app: &App, network: Network) -> String {
    format!(
        "{} · {}",
        network.chain(),
        format::unit_name(app.unit(), network)
    )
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
        ("Fees", figure(period.flows.fees), false),
        ("Transactions", period.flows.transactions.to_string(), false),
        ("Closing balance", figure(period.closing), true),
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
        let row = (row * 2) as i32;
        let classes: &[&str] = if *total { &["total"] } else { &[] };
        let name = label(name, classes);
        name.set_wrap(true);
        name.set_valign(gtk::Align::Start);
        name.set_hexpand(true);
        let value = markup(value, &["numeric"]);
        value.set_xalign(1.0);
        value.set_valign(gtk::Align::Start);
        if *total {
            value.add_css_class("total");
            if row > 0 {
                let rule = gtk::Separator::new(gtk::Orientation::Horizontal);
                grid.attach(&rule, 0, row - 1, 2, 1);
            }
        }
        grid.attach(&name, 0, row, 1, 1);
        grid.attach(&value, 1, row, 1, 1);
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
