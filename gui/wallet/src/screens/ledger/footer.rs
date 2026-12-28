//! Sum exactly the rows in GTK's filtered model. A pending payment can
//! replace a posted one, so keep the two sets of figures separate.

use super::{
    Row, label, table,
    totals::{Movements, Totals},
};
use crate::format::{self, Unit};
use adw::prelude::*;
use gtk::glib;
use hw_client::Transaction;
use std::sync::Arc;

struct Line {
    title: gtk::Label,
    outgoing: gtk::Label,
    incoming: gtk::Label,
}

impl Line {
    fn new(grid: &gtk::Grid, index: i32) -> Self {
        let title = label("", "ledger-muted");
        let outgoing = label("", "ledger-total");
        let incoming = label("", "ledger-total");
        incoming.add_css_class("ledger-incoming");
        for (i, value) in [&title, &outgoing, &incoming].into_iter().enumerate() {
            if i != 0 {
                value.set_xalign(1.);
                value.set_selectable(true);
            }
            grid.attach(value, i as i32, index, 1, 1);
        }
        Self {
            title,
            outgoing,
            incoming,
        }
    }

    fn show(&self, name: &str, values: &Movements, unit: Unit, currency: &str) {
        let amount = |value| format!("{} {currency}", format::total(value, unit));
        self.title.set_text(&format!("{name} · {}", values.count));
        self.outgoing.set_text(&amount(values.outgoing));
        self.incoming.set_text(&amount(values.incoming));
    }
}

pub(super) fn view(
    model: &gtk::FilterListModel,
    rows: &Arc<[Transaction]>,
    unit: Unit,
    currency: &str,
) -> gtk::Grid {
    let grid = gtk::Grid::builder()
        .column_spacing(24)
        .row_spacing(4)
        .css_classes(["ledger-totals"])
        .tooltip_text("Totals for matching transactions. Posted includes unconfirmed history. Dead and replaced transactions are excluded. Pending includes conflicted payments.")
        .build();
    let count = label("", "ledger-count");
    count.set_hexpand(true);
    count.set_wrap(true);
    grid.attach(&count, 0, 0, 1, 1);
    for (column, name) in [(1, "Outgoing"), (2, "Incoming")] {
        let heading = label(name, "ledger-muted");
        heading.set_xalign(1.);
        grid.attach(&heading, column, 0, 1, 1);
    }
    let posted = Line::new(&grid, 1);
    let pending = Line::new(&grid, 2);
    pending.title.add_css_class("ledger-pending-total");
    let rows = rows.clone();
    let currency = currency.to_owned();
    let refresh = move |model: &gtk::FilterListModel| {
        let mut totals = Totals::default();
        for index in 0..model.n_items() {
            let item = model
                .item(index)
                .and_downcast::<glib::BoxedAnyObject>()
                .expect("ledger row");
            totals.add(&rows[item.borrow::<Row>().index]);
        }
        let visible = model.n_items() as usize;
        let mut text = match rows.len() {
            1 if visible == 1 => "1 transaction".to_owned(),
            1 => "0 of 1 transaction".to_owned(),
            all if visible == all => format!("{all} transactions"),
            all => format!("{visible} of {all} transactions"),
        };
        if totals.excluded != 0 {
            text.push_str(&format!(" · {} excluded from totals", totals.excluded));
        }
        count.set_text(&text);
        posted.show("Posted", &totals.posted, unit, &currency);
        pending.show("Pending", &totals.pending, unit, &currency);
        for widget in [&pending.title, &pending.outgoing, &pending.incoming] {
            widget.set_visible(totals.pending.count != 0);
        }
    };
    refresh(model);
    model.connect_items_changed(move |model, _, _, _| refresh(model));
    grid
}

/// Count matches within the current list, keeping unknown totals unknown.
pub(super) fn counts(
    model: &gtk::FilterListModel,
    (singular, plural): (&'static str, &'static str),
) -> gtk::Box {
    let bar = gtk::Box::new(gtk::Orientation::Horizontal, 14);
    bar.add_css_class("ledger-totals");
    let count = label("", "ledger-count");
    count.set_hexpand(true);
    bar.append(&count);
    table::observe(model, move |model| {
        let n = model.n_items();
        let total = model.model().unwrap().n_items();
        let noun = if total == 1 { singular } else { plural };
        let prefix = if n == total {
            String::new()
        } else {
            format!("{n} of ")
        };
        count.set_text(&format!("{prefix}{total} {noun}"));
    });
    bar
}

pub(super) fn listing<T: 'static>(
    model: &gtk::FilterListModel,
    rows: Arc<[T]>,
    unit: Unit,
    currency: &str,
    (singular, plural): (&'static str, &'static str),
    title: Option<&str>,
    amount: fn(&T) -> Option<u64>,
) -> gtk::Box {
    let bar = counts(model, (singular, plural));
    let value = label("", "ledger-total");
    value.set_selectable(true);
    let heading = label(title.unwrap_or_default(), "ledger-muted");
    let known = title.is_some();
    bar.append(&heading);
    bar.append(&value);
    let currency = currency.to_owned();
    let update = move |model: &gtk::FilterListModel| {
        let n = model.n_items();
        let sum: Option<u128> = (0..n)
            .map(|pos| amount(&rows[table::row_index(model, pos)]).map(u128::from))
            .sum();
        let show = known && sum.is_some();
        heading.set_visible(show);
        value.set_visible(show);
        if let Some(sum) = sum {
            value.set_text(&format!("{} {currency}", format::total(sum, unit)));
        }
    };
    table::observe(model, update);
    bar
}
