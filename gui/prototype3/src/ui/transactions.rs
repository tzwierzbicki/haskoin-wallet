//! The ledger of a network: a row for each transaction, the newest at the
//! top, with what went out and came in, and the balance after it, as on a
//! bank statement. A filter bar above it keeps the incoming, the outgoing,
//! the pending or the untagged ones, those of a tag, or those a search
//! finds.

use std::rc::Rc;

use adw::prelude::*;

use super::network::TabView;
use super::table::{Align, Cell, Table, Width};
use super::widgets::{hbox, label, spacer, vbox};
use super::{App, View, transaction};
use crate::figures;
use crate::format;
use crate::model::{Description, Direction, Filter, Network, Status, Time, Unit, search_matches};

/// A row of the ledger, as the table shows it
#[derive(Clone)]
struct Row {
    id: String,
    time: Time,
    description: Description,
    /// The first tag, its class, and how many more
    tag: Option<(String, &'static str, usize)>,
    status: Status,
    outgoing: Option<u64>,
    incoming: Option<u64>,
    balance: Option<u64>,
}

fn rows(app: &App, network: Network) -> Vec<Row> {
    let state = app.ledger.borrow().clone();
    let filter = &Filter::ALL[state.filter.min(Filter::ALL.len() - 1)];
    let (data, portfolio, active) = (app.data(), app.portfolio(), app.active());
    figures::ledger(&portfolio, network)
        .into_iter()
        .filter(|e| filter.keeps(&data, e.tx))
        .filter(|e| {
            let tags = data.tags_of(e.tx);
            state.tag.as_ref().is_none_or(|tag| tags.contains(tag))
        })
        .filter(|e| search_matches(&data, active, e.tx, &state.query))
        .map(|e| {
            let tags = data.tags_of(e.tx);
            let tag = tags.first().map(|name| {
                let class = data.tag(name).map_or("tag-plain", |t| t.colour.css_class());
                (name.clone(), class, tags.len() - 1)
            });
            let (outgoing, incoming) = match e.tx.direction {
                Direction::Incoming => (None, Some(e.tx.amount)),
                Direction::Outgoing | Direction::Internal => (Some(e.tx.amount), None),
            };
            Row {
                id: e.tx.id.clone(),
                time: e.tx.time,
                description: data.describe(active, e.tx),
                tag,
                status: e.tx.status,
                outgoing,
                incoming,
                balance: e.balance,
            }
        })
        .collect()
}

/// The width of the page, in pixels, below which the ledger leaves out
/// the IDs
const IDS_LEAVE: i32 = 880;
/// The width of the page below which the ledger leaves out the tags too
const TAGS_LEAVE: i32 = 750;

/// The ledger of a network, with its filter bar; `search` is the search
/// of the page, in the bar of the view switcher. The description takes
/// the space left by the fixed columns. IDs and tags leave first so that
/// the figures and the status remain visible at narrower widths.
pub fn view(app: &Rc<App>, network: Network, search: &gtk::SearchEntry) -> TabView {
    let rows = rows(app, network);
    let totals = Totals::new();
    let unit = app.unit();
    totals.show(&rows, unit, network);
    let table = Table::new(rows, true);
    table.view.add_css_class("ledger-table");
    table.column("Date", Width::Fixed(119), Align::Start, |row: &Row| {
        let day = format::day(row.time);
        let (year, _, _) = row.time.date();
        let time = format::clock(row.time);
        Cell::markup(format!("{day} <span alpha=\"72%\">{year}</span>"))
            .class("numeric")
            .tooltip(format!("{day} {year}, {time}"))
    });
    let id = table.column("Id", Width::Fixed(92), Align::Start, |row: &Row| {
        Cell::text(format::short_id(&row.id)).mono()
    });
    table.column("Description", Width::Fill, Align::Start, description_cell);
    let tag = table.column("Tag", Width::Fixed(96), Align::Start, register_tag);
    table.column("Status", Width::Fixed(110), Align::Start, status_cell);
    let figure = move |value: Option<u64>| {
        value.map_or_else(|| Cell::text("—").dim(), |sat| Cell::figure(sat, unit))
    };
    table.column(
        "Outgoing",
        Width::Fixed(93),
        Align::End,
        move |row: &Row| figure(row.outgoing),
    );
    table.column(
        "Incoming",
        Width::Fixed(93),
        Align::End,
        move |row: &Row| {
            let cell = figure(row.incoming);
            if row.incoming.is_some() {
                cell.class("ledger-incoming")
            } else {
                cell
            }
        },
    );
    table.column(
        "Balance",
        Width::Fixed(114),
        Align::End,
        move |row: &Row| figure(row.balance).class("ledger-balance"),
    );

    let empty = label("No transaction matches.", &["dim-label", "table-note"]);
    empty.set_valign(gtk::Align::Start);
    let stack = gtk::Stack::new();
    stack.add_named(&table.scrolled(), Some("table"));
    stack.add_named(&empty, Some("empty"));
    let widget = vbox(0);
    widget.append(&filter_bar(app, network, &table, &stack, search, &totals));
    widget.append(&stack);
    widget.append(&totals.widget);
    show_table_or_note(&table, &stack);

    let view = View::of_table(
        app,
        &table,
        &widget,
        "Transactions",
        |row| format!("tx:{}", row.id),
        |app, row| match row {
            Some(row) => transaction::inspect(app, &row.id),
            None => transaction::inspect_nothing(app),
        },
    );
    TabView {
        view,
        leaving: vec![(IDS_LEAVE, id), (TAGS_LEAVE, tag)],
    }
}

/// Keep the tag name visible when a row also gives the count of other tags.
fn register_tag(row: &Row) -> Cell {
    let Some((name, class, more)) = &row.tag else {
        return Cell::empty();
    };
    let shown = Cell::text(name).mark(class);
    if *more == 0 {
        shown
    } else {
        shown.note(format!("+{more}"), "dim-label")
    }
}

/// The status fits on one line. The tooltip also gives the number of
/// confirmations or the full wording of a signed transaction.
fn status_cell(row: &Row) -> Cell {
    let (text, class) = match row.status {
        Status::Confirmed(_) => ("Confirmed", "ledger-confirmed"),
        Status::Unconfirmed => ("Unconfirmed", "ledger-unconfirmed"),
        Status::NotSigned => ("Not signed", "waiting"),
        Status::Signed => ("Not sent", "waiting"),
    };
    Cell::text(text)
        .class("ledger-status")
        .class(class)
        .tooltip(format::status(row.status))
}

/// The description: the label, the contact, or the address cut, dimmed
fn description_cell(row: &Row) -> Cell {
    match &row.description {
        Description::Words(text) => Cell::text(text).class("ledger-description"),
        Description::Address(address) => Cell::text(address).mono().dim(),
    }
}

/// Totals for the rows the register shows, including pending payments.
/// Running balances always come from the full network ledger.
#[derive(Clone)]
struct Totals {
    widget: gtk::Box,
    count: gtk::Label,
    outgoing: gtk::Label,
    incoming: gtk::Label,
}

impl Totals {
    fn new() -> Self {
        let count = label("", &["ledger-count"]);
        let outgoing = label("", &["numeric"]);
        let incoming = label("", &["numeric", "ledger-incoming"]);
        let widget = hbox(16);
        widget.add_css_class("ledger-totals");
        widget.set_tooltip_text(Some(
            "Totals for the rows shown, including pending transactions",
        ));
        widget.append(&count);
        widget.append(&spacer());
        for (title, value) in [("Outgoing", &outgoing), ("Incoming", &incoming)] {
            let pair = hbox(6);
            pair.append(&label(title, &["ledger-count"]));
            pair.append(value);
            widget.append(&pair);
        }
        Self {
            widget,
            count,
            outgoing,
            incoming,
        }
    }

    fn show(&self, rows: &[Row], unit: Unit, network: Network) {
        let outgoing = rows.iter().filter_map(|row| row.outgoing).sum();
        let incoming = rows.iter().filter_map(|row| row.incoming).sum();
        let pending = rows.iter().filter(|row| row.status.is_pending()).count();
        let count = format::plural(rows.len() as i64, "transaction");
        self.count.set_text(&if pending == 0 {
            count
        } else {
            format!("{count} · {pending} pending")
        });
        self.outgoing
            .set_text(&format::amount(outgoing, unit, network));
        self.incoming
            .set_text(&format::amount(incoming, unit, network));
    }
}

/// The filters: a toggle group for the kind of transaction, a menu of the
/// tags, and the search. Each change shows the rows again, on the same
/// transaction when it is still there.
fn filter_bar(
    app: &Rc<App>,
    network: Network,
    table: &Rc<Table<Row>>,
    stack: &gtk::Stack,
    search: &gtk::SearchEntry,
    totals: &Totals,
) -> gtk::Box {
    let kinds = adw::ToggleGroup::new();
    for filter in Filter::ALL {
        kinds.add(adw::Toggle::builder().label(filter.name()).build());
    }
    kinds.set_active(app.ledger.borrow().filter as u32);
    let mut names = vec!["Any tag".to_string()];
    names.extend(app.data().tags.iter().map(|t| t.name.clone()));
    let names = Rc::new(names);
    let tags = gtk::DropDown::from_strings(&names.iter().map(String::as_str).collect::<Vec<_>>());
    tags.set_tooltip_text(Some("Only the transactions of a tag"));
    let chosen = app.ledger.borrow().tag.clone();
    if let Some(index) = chosen.and_then(|tag| (1..names.len()).find(|&index| names[index] == tag))
    {
        tags.set_selected(index as u32);
    }
    search.set_text(&app.ledger.borrow().query);

    let again = {
        let (weak, table, stack) = (Rc::downgrade(app), table.clone(), stack.clone());
        let totals = totals.clone();
        Rc::new(move || {
            let Some(app) = weak.upgrade() else { return };
            let selected = table.selected(|row| row.id.clone());
            let rows = rows(&app, network);
            totals.show(&rows, app.unit(), network);
            table.set_rows(rows);
            if let Some(id) = selected {
                table.select_where(|row| row.id == id);
            }
            show_table_or_note(&table, &stack);
            app.inspect();
        })
    };
    let (weak, show) = (Rc::downgrade(app), again.clone());
    kinds.connect_active_notify(move |kinds| {
        if let Some(app) = weak.upgrade() {
            app.ledger.borrow_mut().filter = kinds.active() as usize;
            show();
        }
    });
    let (weak, show) = (Rc::downgrade(app), again.clone());
    tags.connect_selected_notify(move |tags| {
        if let Some(app) = weak.upgrade() {
            let tag = names
                .get(tags.selected() as usize)
                .filter(|_| tags.selected() > 0);
            app.ledger.borrow_mut().tag = tag.cloned();
            show();
        }
    });
    let (weak, show) = (Rc::downgrade(app), again);
    search.connect_search_changed(move |search| {
        if let Some(app) = weak.upgrade() {
            app.ledger.borrow_mut().query = search.text().to_string();
            show();
        }
    });
    let bar = hbox(6);
    bar.add_css_class("filter-bar");
    bar.add_css_class("ledger-filters");
    bar.append(&kinds);
    bar.append(&spacer());
    bar.append(&tags);
    let density = gtk::ToggleButton::new();
    density.set_label("Compact");
    density.set_tooltip_text(Some("Fit more rows in the ledger"));
    density.add_css_class("flat");
    let view = table.view.downgrade();
    let weak = Rc::downgrade(app);
    density.connect_toggled(move |button| {
        if let Some(app) = weak.upgrade() {
            app.compact_rows.set(button.is_active());
        }
        if let Some(view) = view.upgrade() {
            if button.is_active() {
                view.add_css_class("compact");
            } else {
                view.remove_css_class("compact");
            }
        }
    });
    density.set_active(app.compact_rows.get());
    bar.append(&density);
    bar
}

fn show_table_or_note(table: &Table<Row>, stack: &gtk::Stack) {
    let name = if table.len() > 0 { "table" } else { "empty" };
    stack.set_visible_child_name(name);
}
