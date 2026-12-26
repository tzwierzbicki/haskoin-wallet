//! The summary of the portfolio: the figures of each network, what needs
//! the user, the parts of the balances, and the activity of the last
//! months. The inspector shows the portfolio itself.

use std::rc::Rc;

use adw::prelude::*;

use super::table::{Align, Cell, Table, Width};
use super::widgets::{
    Fields, button, empty_state, hbox, inspector_head, inspector_part, label, markup, network_icon,
    pair, scrolled_page, section, spacer, status_mark, vbox,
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
                &format!("Use Receive to get the first address for {name}."),
            ),
            "Summary",
        )
    } else {
        let (overview, breakdown) = overview(app, &networks);
        let sections = [
            overview.upcast(),
            section("Needs attention", None, &needs_attention(app)),
            monthly_activity(app, &networks),
        ];
        let mut view = View::new(&scrolled_page(&sections), "Summary");
        view.state = Some(Rc::new(breakdown));
        view
    };
    let weak = Rc::downgrade(app);
    view.inspect = Box::new(move || {
        if let Some(app) = weak.upgrade() {
            inspect_portfolio(&app);
        }
    });
    view
}

/// Keep the breakdown next to the totals, without pushing pending
/// payments and the chart out of view.
fn overview(app: &Rc<App>, networks: &[Network]) -> (gtk::Box, gtk::Expander) {
    let grid = gtk::Grid::builder()
        .column_spacing(16)
        .row_spacing(10)
        .build();
    grid.add_css_class("strip");
    let captions = ["Network", "Total", "Spendable", "Unspendable", "Coins"];
    for (i, caption) in captions.iter().enumerate() {
        let title = label(caption, &["caption"]);
        if i > 0 {
            title.set_xalign(1.);
            title.set_hexpand(true);
        }
        grid.attach(&title, i as i32, 0, 1, 1);
    }
    for (row, &network) in networks.iter().enumerate() {
        let row = row as i32 + 1;
        let balance = figures::balance(&app.portfolio(), network);
        let name = network_name(network);
        name.append(&label(
            format::unit_name(app.unit(), network),
            &["dim-label"],
        ));
        grid.attach(&name, 0, row, 1, 1);
        let values = [
            format::figure_markup(balance.total, app.unit()),
            format::figure_markup(balance.spendable, app.unit()),
            format::figure_markup(balance.unspendable(), app.unit()),
            balance.coins.to_string(),
        ];
        for (i, value) in values.iter().enumerate() {
            let number = markup(value, &["figure", "numeric"]);
            if i == 0 {
                number.add_css_class("network-total");
            }
            number.set_xalign(1.);
            grid.attach(&number, i as i32 + 1, row, 1, 1);
        }
    }
    let breakdown = gtk::Expander::builder()
        .label("Balance breakdown")
        .child(&balances(app, networks).view)
        .build();
    breakdown.add_css_class("breakdown");
    let overview = vbox(0);
    overview.add_css_class("overview");
    overview.append(&grid);
    overview.append(&breakdown);
    (overview, breakdown)
}

/// Identify the network in both the totals and the portfolio accounts.
fn network_name(network: Network) -> gtk::Box {
    let name = hbox(8);
    let icon = gtk::Image::from_paintable(Some(&network_icon(network)));
    icon.set_pixel_size(20);
    name.append(&icon);
    name.append(&label(network.chain(), &["heading"]));
    name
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
    table.column("Balance", Width::Fill, Align::Start, |part: &&Part| {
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
    table.column("Description", Width::Fill, Align::Start, |need: &Need| {
        Cell::text(&need.what)
    });
    table.column("Network", Width::Fixed(108), Align::Start, |need: &Need| {
        Cell::text(need.network.chain())
    });
    table.column(
        "Status",
        Width::Fixed(148),
        Align::Start,
        |need: &Need| match need.status {
            Some(status) => {
                let cell = Cell::text(format::status(status))
                    .class("waiting")
                    .class("caption");
                status_mark(status).map_or(cell.clone(), |mark| cell.mark(mark))
            }
            None => Cell::text("Untagged").dim().mark("tag-plain"),
        },
    );
    table.column(
        "Amount",
        Width::Fixed(98),
        Align::End,
        move |need: &Need| {
            need.amount
                .map_or(Cell::empty(), |sat| Cell::figure(sat, unit))
        },
    );
    let weak = Rc::downgrade(app);
    table.custom_column(
        "",
        Width::Fixed(92),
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
                what: format::plural(*count as i64, "transaction"),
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
                    // Show all untagged transactions even if the previous
                    // ledger had an active search or tag filter.
                    *app.ledger.borrow_mut() = super::LedgerState {
                        filter: 4,
                        ..Default::default()
                    };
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
    let controls = hbox(20);
    controls.append(&chart::legend());
    if networks.len() > 1 {
        controls.append(&choice);
    }
    section("Monthly activity", Some(controls.upcast_ref()), &content)
}

/// A figure of a month, read from its figures
type MonthFigure = fn(&MonthFigures) -> u64;

fn months_table(unit: Unit, mut months: Vec<MonthFigures>) -> Rc<Table<MonthFigures>> {
    months.reverse();
    let table = Table::new(months, false);
    table.column("Month", Width::Fill, Align::Start, |m: &MonthFigures| {
        Cell::text(format!("{} {}", format::month_short(m.month), m.month.year))
    });
    table.column(
        "Transactions",
        Width::Fixed(98),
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
            Width::Fixed(if title == "Closing balance" { 130 } else { 96 }),
            Align::End,
            move |m: &MonthFigures| Cell::figure(value(m), unit),
        );
    }
    table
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
    pair(
        &fields,
        ("Wallet", &wallet.name),
        ("Fingerprint", &wallet.fingerprint),
    );
    fields.text("Created", &format::date_time(portfolio.created));
    fields.text(
        "Last sync",
        &format!(
            "{} · {}",
            format::date_time(portfolio.synced),
            format::ago(portfolio.synced, data.now)
        ),
    );
    pair(
        &fields,
        (
            "Addresses given out",
            &portfolio.addresses.len().to_string(),
        ),
        ("Transactions", &portfolio.transactions.len().to_string()),
    );
    body.append(&inspector_part("Details", &fields.widget));

    let accounts = vbox(14);
    let kinds = portfolio.accounts();
    for &network in &portfolio.networks {
        let line = network_name(network);
        let kinds: Vec<_> = kinds
            .iter()
            .filter(|(chain, _)| *chain == network)
            .map(|(_, kind)| kind.name())
            .collect();
        line.append(&spacer());
        line.append(&label(&kinds.join(", "), &["monospace"]));
        accounts.append(&line);
    }
    if accounts.first_child().is_none() {
        accounts.append(&label("No accounts yet", &["dim-label"]));
    }
    body.append(&inspector_part("Accounts", &accounts));
    drop(data);
    app.set_selected_tx(None);
    let switch = button("Switch Portfolio…", &[]);
    switch.set_action_name(Some("win.switch-portfolio"));
    switch.set_tooltip_text(Some("Switch Portfolio (Ctrl+P)"));
    app.show_details("Portfolio", &body, &[switch]);
}
