//! The summary of the portfolio: the figures of each network, what needs
//! the user, the parts of the balances, and the activity of the last
//! months. The inspector shows the portfolio itself.

use std::rc::Rc;

use adw::prelude::*;

use super::table::{Align, Cell, Table, Width, escape};
use super::widgets::{
    Fields, button, empty_state, hbox, inspector_head, inspector_part, label, markup,
    scrolled_page, section, status_mark, vbox,
};
use super::{App, Page, View, chart, transaction};
use crate::figures::{self, Balance, MonthFigures};
use crate::format;
use crate::model::{Attention, Network, Status, Unit, attention};

/// The summary of the active portfolio
pub fn page(app: &Rc<App>) -> View {
    let networks = app.portfolio().networks.clone();
    let mut view = if networks.is_empty() {
        let name = app.portfolio().name.clone();
        View::new(
            &empty_state(
                "No addresses yet",
                &format!(
                    "{name} has no address on any network yet. Receive… gives out its first one."
                ),
            ),
            "Summary",
        )
    } else {
        let sections = [
            strips(app, &networks).upcast(),
            section("Balances", None, &balances(app, &networks).view),
            section("Needs attention", None, &needs_attention(app)),
            monthly_activity(app, &networks),
        ];
        View::new(&scrolled_page(&sections), "Summary")
    };
    let weak = Rc::downgrade(app);
    view.inspect = Box::new(move || {
        if let Some(app) = weak.upgrade() {
            inspect_portfolio(&app);
        }
    });
    view
}

/// The figures of each network, the networks one under the other so that
/// their figures line up
fn strips(app: &App, networks: &[Network]) -> gtk::Grid {
    let grid = gtk::Grid::builder()
        .column_spacing(40)
        .row_spacing(4)
        .build();
    grid.add_css_class("strip");
    let captions = ["Total", "Spendable", "Unspendable", "Coins"];
    for (i, caption) in captions.iter().enumerate() {
        grid.attach(
            &label(caption, &["caption", "dim-label"]),
            i as i32 + 1,
            0,
            1,
            1,
        );
    }
    for (row, &network) in networks.iter().enumerate() {
        let row = row as i32 + 1;
        let b = figures::balance(&app.portfolio(), network);
        let name = label(network.chain(), &["heading"]);
        name.set_valign(gtk::Align::Baseline);
        grid.attach(&name, 0, row, 1, 1);
        let unit = format::unit_name(app.unit(), network);
        for (i, sat) in [b.total, b.spendable, b.unspendable()]
            .into_iter()
            .enumerate()
        {
            let figure = format!(
                "{} <span size=\"71%\" alpha=\"58%\">{}</span>",
                format::figure_markup(sat, app.unit()),
                escape(unit)
            );
            grid.attach(
                &markup(&figure, &["figure", "numeric"]),
                i as i32 + 1,
                row,
                1,
                1,
            );
        }
        grid.attach(
            &markup(&b.coins.to_string(), &["figure", "numeric"]),
            4,
            row,
            1,
            1,
        );
    }
    grid
}

/// A part of a balance, as a row of the table of balances
struct Part {
    name: &'static str,
    total: bool,
    value: fn(&Balance) -> u64,
}

const PARTS: [Part; 6] = [
    Part {
        name: "Spendable",
        total: false,
        value: |b| b.spendable,
    },
    Part {
        name: "Locked by tx",
        total: false,
        value: |b| b.locked_by_tx,
    },
    Part {
        name: "Locked by you",
        total: false,
        value: |b| b.locked_by_you,
    },
    Part {
        name: "Locked by tag",
        total: false,
        value: |b| b.locked_by_tag,
    },
    Part {
        name: "Not spendable yet",
        total: false,
        value: |b| b.not_spendable_yet,
    },
    Part {
        name: "Total",
        total: true,
        value: |b| b.total,
    },
];

/// The parts of the balances of `hw balances -v`, a column for each
/// network, as a balance sheet has them
fn balances(app: &Rc<App>, networks: &[Network]) -> Rc<Table<&'static Part>> {
    let table = Table::new(PARTS.iter().collect(), false);
    table.column("", Width::Fill, Align::Start, |part: &&Part| {
        let cell = Cell::text(part.name);
        if part.total {
            cell.class("total")
        } else {
            cell
        }
    });
    for &network in networks {
        let balance = figures::balance(&app.portfolio(), network);
        let unit = app.unit();
        let title = format!("{}, {}", network.chain(), format::unit_name(unit, network));
        table.column(
            &title,
            Width::Fixed(170),
            Align::End,
            move |part: &&Part| {
                let cell = Cell::figure((part.value)(&balance), unit);
                if part.total {
                    cell.class("total")
                } else {
                    cell
                }
            },
        );
    }
    table
}

/// A row of the table of what needs the user
struct Need {
    attention: Attention,
    what: String,
    network: Network,
    status: Option<Status>,
    amount: Option<u64>,
}

fn needs_attention(app: &Rc<App>) -> gtk::Widget {
    let rows = needs(app);
    if rows.is_empty() {
        let none = label("Nothing waits for you.", &["dim-label"]);
        none.add_css_class("table-note");
        return none.upcast();
    }
    let unit = app.unit();
    let table = Table::new(rows, false);
    table.column("What", Width::Fill, Align::Start, |need: &Need| {
        Cell::text(&need.what)
    });
    table.column("Network", Width::Fixed(116), Align::Start, |need: &Need| {
        Cell::text(need.network.chain())
    });
    table.column(
        "Status",
        Width::Fixed(150),
        Align::Start,
        |need: &Need| match need.status {
            Some(status) => {
                let cell = Cell::text(format::status(status)).class("waiting");
                status_mark(status).map_or(cell.clone(), |mark| cell.mark(mark))
            }
            None => Cell::empty(),
        },
    );
    table.column(
        "Amount",
        Width::Fixed(112),
        Align::End,
        move |need: &Need| {
            need.amount
                .map_or(Cell::empty(), |sat| Cell::figure(sat, unit))
        },
    );
    let weak = Rc::downgrade(app);
    table.custom_column(
        "",
        Width::Fixed(104),
        Align::End,
        move || action_button(&weak),
        |button: &gtk::Button, need: &Need| {
            let (text, key) = match &need.attention {
                Attention::NotSigned(id) => ("Sign…", format!("sign:{id}")),
                Attention::NotSent(id) => ("Send", format!("send:{id}")),
                Attention::Untagged(network, _) => ("Show", format!("untagged:{}", network.name())),
            };
            button.set_label(text);
            button.set_widget_name(&key);
        },
    );
    table.view.clone().upcast()
}

fn needs(app: &App) -> Vec<Need> {
    let data = app.data();
    let portfolio = app.portfolio();
    attention(&data, &portfolio)
        .into_iter()
        .map(|item| match &item {
            Attention::NotSigned(id) | Attention::NotSent(id) => {
                let tx = portfolio.transaction(id).expect("a pending transaction");
                Need {
                    what: data.title_of(app.active(), tx),
                    network: tx.network,
                    status: Some(tx.status),
                    amount: Some(tx.amount),
                    attention: item.clone(),
                }
            }
            Attention::Untagged(network, count) => Need {
                what: format!(
                    "{} without a tag",
                    format::plural(*count as i64, "transaction")
                ),
                network: *network,
                status: None,
                amount: None,
                attention: item.clone(),
            },
        })
        .collect()
}

/// The button of a row of what needs the user. Its name says what it
/// does: sign or send a transaction, or show the transactions untagged.
fn action_button(app: &std::rc::Weak<App>) -> gtk::Button {
    let button = button("", &["small-button"]);
    let weak = app.clone();
    button.connect_clicked(move |button| {
        let Some(app) = weak.upgrade() else { return };
        let name = button.widget_name();
        match name.split_once(':') {
            Some(("sign", id)) => transaction::sign(&app, id),
            Some(("send", id)) => transaction::send_signed(&app, id),
            Some(("untagged", network)) => {
                let network = Network::ALL.into_iter().find(|n| n.name() == network);
                if let Some(network) = network {
                    app.ledger.borrow_mut().filter = 4;
                    app.ledger.borrow_mut().tab = super::network::Tab::Transactions;
                    app.show(Page::Network(network));
                }
            }
            _ => {}
        }
    });
    button
}

/// The last six months of a network, as a chart and as a table; a toggle
/// group chooses the network
fn monthly_activity(app: &Rc<App>, networks: &[Network]) -> gtk::Widget {
    let content = vbox(0);
    // The table under the chart reaches the edges, as the other tables
    content.add_css_class("full-width");
    let choice = adw::ToggleGroup::new();
    for network in networks {
        choice.add(
            adw::Toggle::builder()
                .name(network.name())
                .label(network.chain())
                .build(),
        );
    }
    let show = {
        let (weak, content) = (Rc::downgrade(app), content.clone());
        move |name: Option<&str>| {
            let Some(app) = weak.upgrade() else { return };
            let network = Network::ALL
                .into_iter()
                .find(|n| Some(n.name()) == name)
                .unwrap_or(Network::Btc);
            while let Some(child) = content.first_child() {
                content.remove(&child);
            }
            let months = figures::monthly(&app.portfolio(), network, app.data().now, 6);
            content.append(&chart::monthly(&months, app.unit(), network));
            content.append(&months_table(app.unit(), months).view);
        }
    };
    show(networks.first().map(|n| n.name()));
    choice.connect_active_name_notify(move |choice| show(choice.active_name().as_deref()));
    let end = (networks.len() > 1).then(|| choice.upcast::<gtk::Widget>());
    section("Monthly activity", end.as_ref(), &content)
}

/// A figure of a month, read from its figures
type MonthFigure = fn(&MonthFigures) -> u64;

fn months_table(unit: Unit, mut months: Vec<MonthFigures>) -> Rc<Table<MonthFigures>> {
    months.reverse();
    let table = Table::new(months, false);
    table.column("Month", Width::Fill, Align::Start, |m: &MonthFigures| {
        Cell::text(format::month_name(m.month))
    });
    table.column(
        "Transactions",
        Width::Fixed(112),
        Align::End,
        |m: &MonthFigures| Cell::count(m.flows.transactions),
    );
    let amounts: [(&str, MonthFigure); 4] = [
        ("Incoming", |m| m.flows.incoming),
        ("Outgoing", |m| m.flows.outgoing),
        ("Fees", |m| m.flows.fees),
        ("Closing balance", |m| m.closing),
    ];
    for (title, value) in amounts {
        table.column(
            title,
            Width::Fixed(124),
            Align::End,
            move |m: &MonthFigures| Cell::figure(value(m), unit),
        );
    }
    table
}

/// A list that may be empty, as "none" when it is
fn or_none(list: String) -> String {
    if list.is_empty() { "none".into() } else { list }
}

/// The portfolio in the inspector: its wallet, its accounts, its sync
fn inspect_portfolio(app: &Rc<App>) {
    let data = app.data();
    let active = app.active();
    let (wallet, portfolio) = (data.wallet(active), data.portfolio(active));
    let line = label(
        portfolio.description.as_deref().unwrap_or("No description"),
        &["dim-label"],
    );
    let body = vbox(0);
    body.append(&inspector_head(&portfolio.name, &line));
    let fields = Fields::new();
    fields.text("Wallet", &wallet.name);
    fields.mono("Fingerprint", &wallet.fingerprint);
    fields.text("Created", &format::date_time(portfolio.created));
    let networks: Vec<&str> = portfolio.networks.iter().map(|n| n.chain()).collect();
    fields.text("Networks", &or_none(networks.join(", ")));
    let accounts = vbox(2);
    for (network, kind) in portfolio.accounts() {
        let account = hbox(8);
        account.append(&label(network.name(), &[]));
        account.append(&label(kind.name(), &["monospace"]));
        accounts.append(&account);
    }
    if accounts.first_child().is_none() {
        accounts.append(&label("none", &["dim-label"]));
    }
    fields.widget("Accounts", &accounts);
    fields.text(
        "Addresses given out",
        &portfolio.addresses.len().to_string(),
    );
    fields.text("Transactions", &portfolio.transactions.len().to_string());
    fields.text(
        "Last sync",
        &format!(
            "{}, {}",
            format::date_time(portfolio.synced),
            format::ago(portfolio.synced, data.now)
        ),
    );
    body.append(&inspector_part("Details", &fields.widget));
    let title = "Portfolio";
    drop(data);
    app.set_selected_tx(None);
    app.show_details(title, &body, &[]);
}
