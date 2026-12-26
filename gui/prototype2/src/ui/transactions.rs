//! The ledger of a network: a row for each transaction, the newest at the
//! top, with what went out and came in, and the balance after it, as on a
//! bank statement. A filter bar above it keeps the incoming, the outgoing,
//! the pending or the untagged ones, those of a tag, or those a search
//! finds.

use std::rc::Rc;

use adw::prelude::*;

use super::network::TabView;
use super::table::{Align, Cell, Table, Width, tag_cell};
use super::widgets::{hbox, label, status_mark, vbox};
use super::{App, View, transaction};
use crate::figures;
use crate::format;
use crate::model::{Description, Direction, Filter, Network, Status, Time, search_matches};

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
/// the ids: the description then keeps about 160 pixels (see `view`)
const IDS_LEAVE: i32 = 830;
/// The width of the page below which the ledger leaves out the tags too
const TAGS_LEAVE: i32 = 740;

/// The ledger of a network, with its filter bar; `search` is the search
/// of the page, in the bar of the view switcher. Each column but the
/// description just fits its content and title: 576 pixels for Date, the
/// marker, Tag and the figures, 92 more for Id. The description takes the
/// rest, and the columns leave before it is narrower than 160 pixels:
/// 576 + 92 + 160 = 828 for Id, 576 + 160 = 736 for Tag.
pub fn view(app: &Rc<App>, network: Network, search: &gtk::SearchEntry) -> TabView {
    let table = Table::new(rows(app, network), true);
    let unit = app.unit();
    table.column("Date", Width::Fixed(120), Align::Start, |row: &Row| {
        let markup = format!(
            "{} <span alpha=\"72%\">{}</span>",
            format::day(row.time),
            format::clock(row.time)
        );
        Cell::markup(markup).class("numeric")
    });
    let id = table.column("Id", Width::Fixed(92), Align::Start, |row: &Row| {
        Cell::text(format::short_id(&row.id)).mono()
    });
    table.column("", Width::Fixed(32), Align::Start, marker_cell);
    table.column("Description", Width::Fill, Align::Start, description_cell);
    let tag = table.column("Tag", Width::Fixed(112), Align::Start, |row: &Row| {
        let tag = row.tag.as_ref();
        tag_cell(
            tag.map(|t| t.0.as_str()),
            tag.map(|t| t.1),
            tag.map_or(0, |t| t.2),
        )
    });
    let figure =
        move |value: Option<u64>| value.map_or(Cell::empty(), |sat| Cell::figure(sat, unit));
    table.column(
        "Outgoing",
        Width::Fixed(100),
        Align::End,
        move |row: &Row| figure(row.outgoing),
    );
    table.column(
        "Incoming",
        Width::Fixed(100),
        Align::End,
        move |row: &Row| figure(row.incoming),
    );
    table.column(
        "Balance",
        Width::Fixed(112),
        Align::End,
        move |row: &Row| balance_cell(row, figure(row.balance)),
    );

    let empty = label("No transaction matches.", &["dim-label", "table-note"]);
    empty.set_valign(gtk::Align::Start);
    let stack = gtk::Stack::new();
    stack.add_named(&table.scrolled(), Some("table"));
    stack.add_named(&empty, Some("empty"));
    let widget = vbox(0);
    widget.append(&filter_bar(app, network, &table, &stack, search));
    widget.append(&stack);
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

/// The marker of the status: an amber dot for what waits for the user, a
/// hollow one for what waits for a block, nothing for a confirmed
/// transaction. Its tooltip says the status in words.
fn marker_cell(row: &Row) -> Cell {
    let cell = Cell::empty().tooltip(format::status(row.status));
    status_mark(row.status).map_or(cell.clone(), |mark| cell.mark(mark))
}

/// The description: the label, the contact, or the address cut, dimmed
fn description_cell(row: &Row) -> Cell {
    match &row.description {
        Description::Words(text) => Cell::text(text),
        Description::Address(address) => Cell::text(address).mono().dim(),
    }
}

/// The balance after the transaction. A pending transaction has none, as
/// it does not count yet: its cell says why, in amber, where the balance
/// would be. This keeps the width of the description for its words. The
/// words are short, to fit the column: the tooltip of the marker and the
/// inspector say "Signed, not sent" in full.
fn balance_cell(row: &Row, balance: Cell) -> Cell {
    match row.status {
        Status::NotSigned => Cell::empty().note("Not signed", "waiting"),
        Status::Signed => Cell::empty().note("Not sent", "waiting"),
        Status::Unconfirmed | Status::Confirmed(_) => balance,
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
    if let Some(index) = chosen.and_then(|tag| names.iter().position(|n| *n == tag)) {
        tags.set_selected(index as u32);
    }
    search.set_text(&app.ledger.borrow().query);

    let again = {
        let (weak, table, stack) = (Rc::downgrade(app), table.clone(), stack.clone());
        Rc::new(move || {
            let Some(app) = weak.upgrade() else { return };
            let selected = table.selected(|row| row.id.clone());
            table.set_rows(rows(&app, network));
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
    let bar = hbox(12);
    bar.add_css_class("filter-bar");
    bar.append(&kinds);
    bar.append(&super::widgets::spacer());
    bar.append(&tags);
    bar
}

fn show_table_or_note(table: &Table<Row>, stack: &gtk::Stack) {
    let name = if table.len() > 0 { "table" } else { "empty" };
    stack.set_visible_child_name(name);
}
