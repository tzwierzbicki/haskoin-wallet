//! Overview of all networks. The activity chart and the work queue share
//! a row when there is room. Each recent transaction opens in its ledger.

use super::table::{Align, Cell, Table, Width};
use super::widgets::{
    button, empty_state, hbox, label, mark, markup, network_icon, spacer, status_line, vbox,
};
use super::{App, LedgerState, Page, View, chart, transaction};
use crate::figures::{self, Balance, MonthFigures};
use crate::format;
use crate::model::{Attention, Direction, Network, Transaction, Unit, attention};
use adw::prelude::*;
use std::rc::Rc;

pub fn page(app: &Rc<App>) -> View {
    app.set_selected_tx(None);
    let networks = app.portfolio().networks.clone();
    if networks.is_empty() {
        let name = app.portfolio().name.clone();
        return View::new(
            &empty_state(
                "No addresses yet",
                &format!("Use Receive to get the first address for {name}."),
            ),
            "Overview",
        );
    }
    let body = vbox(0);
    body.add_css_class("overview");
    let title = hbox(12);
    title.add_css_class("overview-title");
    title.append(&label("Portfolio overview", &["title-1"]));
    title.append(&spacer());
    title.append(&label(
        &format::date(app.data().now),
        &["subtle", "numeric"],
    ));
    body.append(&title);

    let totals = adw::WrapBox::builder().child_spacing(1).build();
    totals.add_css_class("overview-balances");
    for &network in &networks {
        totals.append(&balance(app, network));
    }
    body.append(&totals);
    let breakdown = gtk::Expander::builder()
        .label("Balance breakdown")
        .child(&balances(app, &networks).view)
        .build();
    breakdown.add_css_class("breakdown");
    body.append(&breakdown);
    let activity = adw::WrapBox::builder()
        .child_spacing(1)
        .line_spacing(1)
        .build();
    activity.add_css_class("activity");
    activity.append(&monthly_activity(app, &networks));
    activity.append(&needs_attention(app));
    body.append(&activity);
    let narrow = adw::Breakpoint::new(
        adw::BreakpointCondition::parse("max-width: 870sp").expect("narrow width"),
    );
    let compact = adw::Breakpoint::new(
        adw::BreakpointCondition::parse("max-width: 720sp").expect("compact width"),
    );
    body.append(&recent(app, &narrow, &compact));
    let scroll = gtk::ScrolledWindow::builder()
        .child(&body)
        .vexpand(true)
        .hscrollbar_policy(gtk::PolicyType::Never)
        .build();
    let bin = adw::BreakpointBin::builder()
        .child(&scroll)
        .width_request(600)
        .height_request(300)
        .build();
    bin.add_breakpoint(narrow);
    bin.add_breakpoint(compact);
    let mut view = View::new(&bin, "Overview");
    view.state = Some(Rc::new(breakdown));
    view
}

fn open_ledger(app: &Rc<App>, network: Network, filter: usize) {
    // A previous search or selected tag could otherwise hide the target.
    *app.ledger.borrow_mut() = LedgerState {
        filter,
        ..Default::default()
    };
    app.show(Page::Network(network));
}

fn balance(app: &Rc<App>, network: Network) -> gtk::Button {
    let unit = app.unit();
    let balance = figures::balance(&app.portfolio(), network);
    let body = vbox(10);
    let heading = hbox(9);
    let icon = gtk::Image::from_paintable(Some(&network_icon(network)));
    icon.set_pixel_size(22);
    heading.append(&icon);
    heading.append(&label(network.chain(), &["heading", "overview-heading"]));
    heading.append(&label(
        &format::plural(balance.coins as i64, "coin"),
        &["subtle"],
    ));
    heading.append(&spacer());
    heading.append(&gtk::Image::from_icon_name("go-next-symbolic"));
    let total = hbox(10);
    total.append(&markup(
        &format::figure_markup(balance.total, unit),
        &["balance-value", "numeric"],
    ));
    total.append(&label(
        format::unit_name(unit, network),
        &["subtle", "heading"],
    ));
    total.append(&spacer());
    total.append(&chart::history(app, network));
    body.append(&heading);
    body.append(&total);
    let line = hbox(8);
    for (name, value) in [
        ("Spendable", balance.spendable),
        ("Unspendable", balance.unspendable()),
    ] {
        if line.first_child().is_some() {
            line.append(&spacer());
        }
        line.append(&label(name, &["subtle"]));
        line.append(&markup(
            &format::figure_markup(value, unit),
            &["numeric", "total"],
        ));
    }
    body.append(&line);
    let button = gtk::Button::builder()
        .child(&body)
        .hexpand(true)
        .css_classes(["flat", "balance"])
        .tooltip_text(format!("Open {} transactions", network.chain()))
        .build();
    let weak = Rc::downgrade(app);
    button.connect_clicked(move |_| {
        if let Some(app) = weak.upgrade() {
            open_ledger(&app, network, 0);
        }
    });
    button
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

fn heading(text: &str) -> gtk::Box {
    let heading = hbox(10);
    heading.add_css_class("activity-heading");
    heading.append(&label(text, &["heading", "overview-heading"]));
    heading
}

fn needs_attention(app: &Rc<App>) -> gtk::Box {
    let body = vbox(0);
    body.set_hexpand(true);
    body.add_css_class("queue");
    let needs = attention(&app.data(), &app.portfolio());
    let title = heading("Needs attention");
    if needs.is_empty() {
        body.append(&title);
        body.append(&label("No outstanding tasks", &["subtle"]));
        return body;
    }
    title.append(&label(
        &needs.len().to_string(),
        &["queue-count", "heading"],
    ));
    body.append(&title);
    for task in needs {
        body.append(&task_row(app, task));
    }
    body
}

fn task_row(app: &Rc<App>, task: Attention) -> gtk::Box {
    let portfolio = app.portfolio();
    let row = hbox(11);
    row.add_css_class("task");
    let (title, detail, action) = match &task {
        Attention::NotSigned(id) | Attention::NotSent(id) => {
            let tx = portfolio.transaction(id).expect("a pending payment");
            row.append(&mark("status-waiting"));
            let action = if matches!(task, Attention::NotSigned(_)) {
                "Sign…"
            } else {
                "Send"
            };
            (
                app.data().title_of(app.active(), tx),
                format!(
                    "{}   ·   {}",
                    format::status(tx.status),
                    format::amount(tx.amount, app.unit(), tx.network)
                ),
                action,
            )
        }
        Attention::Untagged(network, count) => {
            row.append(&mark("tag-plain"));
            (
                format!(
                    "{} without tags",
                    format::plural(*count as i64, "transaction")
                ),
                network.chain().to_string(),
                "Show",
            )
        }
    };
    let text = vbox(2);
    text.set_valign(gtk::Align::Center);
    text.set_hexpand(true);
    let name = label(&title, &["total"]);
    name.set_ellipsize(gtk::pango::EllipsizeMode::End);
    name.set_tooltip_text(Some(&title));
    text.append(&name);
    text.append(&label(&detail, &["subtle", "task-detail", "numeric"]));
    row.append(&text);
    let action = button(action, &["small-button"]);
    let weak = Rc::downgrade(app);
    action.connect_clicked(move |_| {
        let Some(app) = weak.upgrade() else { return };
        match &task {
            Attention::NotSigned(id) => transaction::sign(&app, id),
            Attention::NotSent(id) => transaction::send_signed(&app, id),
            Attention::Untagged(network, _) => open_ledger(&app, *network, 4),
        }
    });
    row.append(&action);
    row
}

fn monthly_activity(app: &Rc<App>, networks: &[Network]) -> gtk::Box {
    let body = vbox(0);
    body.add_css_class("flows");
    body.set_hexpand(true);
    let title = heading("Monthly activity");
    title.append(&spacer());
    let choice = adw::ToggleGroup::new();
    let plots = gtk::Stack::new();
    for &network in networks {
        choice.add(
            adw::Toggle::builder()
                .name(network.name())
                .label(network.coin().to_uppercase())
                .build(),
        );
        let months = figures::monthly(&app.portfolio(), network, app.data().now, 6);
        plots.add_named(
            &chart::monthly(&months, app.unit(), network),
            Some(network.name()),
        );
    }
    choice.set_active_name(Some(networks[0].name()));
    choice
        .bind_property("active-name", &plots, "visible-child-name")
        .sync_create()
        .build();
    title.append(&choice);
    body.append(&title);
    let key = hbox(10);
    key.add_css_class("flow-key");
    key.append(&chart::legend());
    key.append(&spacer());
    let amounts = button("View figures", &["flat", "accent"]);
    let weak = Rc::downgrade(app);
    let networks = networks.to_vec();
    amounts.connect_clicked(move |_| {
        if let Some(app) = weak.upgrade() {
            show_months(&app, networks[choice.active() as usize]);
        }
    });
    key.append(&amounts);
    body.append(&key);
    body.append(&plots);
    body
}

pub(super) fn show_months(app: &Rc<App>, network: Network) {
    let months = figures::monthly(&app.portfolio(), network, app.data().now, 6);
    let title = format!(
        "Monthly activity · {} ({})",
        network.chain(),
        format::unit_name(app.unit(), network)
    );
    let view = adw::ToolbarView::new();
    let header = adw::HeaderBar::new();
    header.set_title_widget(Some(&label(&title, &["heading"])));
    view.add_top_bar(&header);
    let table = months_table(app.unit(), months);
    let scroll = gtk::ScrolledWindow::builder()
        .propagate_natural_height(true)
        .child(&table.view)
        .build();
    view.set_content(Some(&scroll));
    let dialog = adw::Dialog::builder()
        .title(title)
        .content_width(780)
        .child(&view)
        .build();
    dialog.present(Some(&app.window));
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

/// Pending payments already appear in the work queue. Here the newest
/// movement on either chain comes first, independent of confirmations.
fn recent(app: &Rc<App>, narrow: &adw::Breakpoint, compact: &adw::Breakpoint) -> gtk::Box {
    let body = vbox(0);
    body.add_css_class("recent");
    body.append(&heading("Recent transactions"));
    let portfolio = app.portfolio();
    let mut txs: Vec<_> = portfolio
        .transactions
        .iter()
        .filter(|tx| tx.counts())
        .collect();
    txs.sort_by_key(|tx| std::cmp::Reverse(tx.time));
    if txs.is_empty() {
        body.append(&label("No transactions yet", &["table-note", "subtle"]));
    }
    for tx in txs.into_iter().take(6) {
        body.append(&recent_row(app, tx, narrow, compact));
    }
    body
}

fn recent_row(
    app: &Rc<App>,
    tx: &Transaction,
    narrow: &adw::Breakpoint,
    compact: &adw::Breakpoint,
) -> gtk::Button {
    let title = app.data().title_of(app.active(), tx);
    let network = tx.network;
    let (arrow, sign) = match tx.direction {
        Direction::Incoming => ("go-down-symbolic", "+"),
        Direction::Outgoing => ("go-up-symbolic", "−"),
        Direction::Internal => ("view-refresh-symbolic", "−"),
    };
    let row = hbox(12);
    let icon = gtk::Image::from_icon_name(arrow);
    icon.add_css_class("direction");
    icon.set_valign(gtk::Align::Center);
    row.append(&icon);
    let date = label(&format::day(tx.time), &["numeric", "subtle"]);
    date.set_width_chars(7);
    row.append(&date);
    let text = label(&title, &["total"]);
    text.set_hexpand(true);
    text.set_ellipsize(gtk::pango::EllipsizeMode::End);
    row.append(&text);
    let tags = hbox(6);
    tags.add_css_class("recent-tag");
    let data = app.data();
    let names = data.tags_of(tx);
    if let Some(name) = names.first() {
        let class = data
            .tag(name)
            .map_or("tag-plain", |tag| tag.colour.css_class());
        tags.append(&mark(class));
        let tag = label(name, &["subtle"]);
        tag.set_ellipsize(gtk::pango::EllipsizeMode::End);
        tag.set_max_width_chars(13);
        tags.append(&tag);
        tags.set_tooltip_text(Some(&names.join(", ")));
    }
    for breakpoint in [narrow, compact] {
        breakpoint.add_setter(&tags, "visible", Some(&false.to_value()));
    }
    row.append(&tags);
    row.append(&gtk::Image::from_paintable(Some(&network_icon(network))));
    row.append(&label(
        &network.coin().to_uppercase(),
        &["subtle", "heading"],
    ));
    let status = status_line(tx.status);
    status.add_css_class("recent-status");
    compact.add_setter(&status, "visible", Some(&false.to_value()));
    row.append(&status);
    let value = markup(
        &format!("{sign}{}", format::figure_markup(tx.amount, app.unit())),
        &["numeric", "heading"],
    );
    value.set_xalign(1.);
    value.set_width_chars(13);
    if tx.direction == Direction::Incoming {
        value.add_css_class("accent");
        icon.add_css_class("incoming");
    }
    row.append(&value);
    if app.unit() != Unit::Coin {
        row.append(&label(format::unit_name(app.unit(), network), &["subtle"]));
    }
    row.append(&gtk::Image::from_icon_name("go-next-symbolic"));
    let tip = format!(
        "{} · {} · {} · {}",
        title,
        format::date_time(tx.time),
        tx.direction.word(),
        format::amount(tx.amount, app.unit(), network)
    );
    let button = gtk::Button::builder()
        .css_classes(["flat", "movement"])
        .child(&row)
        .tooltip_text(tip)
        .build();
    let key = format!("tx:{}", tx.id);
    let weak = Rc::downgrade(app);
    button.connect_clicked(move |_| {
        if let Some(app) = weak.upgrade() {
            open_ledger(&app, network, 0);
            if app.select(&key) {
                app.reveal_details();
            }
        }
    });
    button
}
