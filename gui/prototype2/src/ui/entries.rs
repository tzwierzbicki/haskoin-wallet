//! The entries of a transaction, as hw shows them: where it takes coins
//! from, and what it pays to. An address of the portfolio is named by its
//! path; another is named by its contact, if any, above it in full.

use adw::prelude::*;

use super::App;
use super::table::escape;
use super::widgets::{label, markup, mono_label};
use crate::format;
use crate::model::{Line, Transaction};

/// The entries in a grid: the role, what the address is, its amount
pub fn entries(app: &App, tx: &Transaction) -> gtk::Grid {
    let grid = gtk::Grid::builder()
        .column_spacing(12)
        .row_spacing(2)
        .build();
    grid.add_css_class("entries");
    let mut row = 0;
    let groups = [("From", &tx.from), ("To", &tx.to), ("Change", &tx.change)];
    for (role, lines) in groups {
        for (i, line) in lines.iter().enumerate() {
            let role = label(if i == 0 { role } else { "" }, &["caption", "dim-label"]);
            role.set_valign(gtk::Align::Baseline);
            grid.attach(&role, 0, row, 1, 1);
            row = entry(app, tx, line, &grid, row);
        }
    }
    grid
}

/// One entry, on one row for an address of the portfolio and on two for
/// another; the next row of the grid
fn entry(app: &App, tx: &Transaction, line: &Line, grid: &gtk::Grid, row: i32) -> i32 {
    // A payment from another wallet does not say what each of its
    // addresses spent: the coins are the payer's
    let amount = (line.path.is_some() || tx.from.iter().all(|l| !std::ptr::eq(l, line)))
        .then(|| format::figure_markup(line.amount, app.unit()));
    let figure = markup(&amount.unwrap_or_default(), &["numeric"]);
    figure.set_xalign(1.0);
    figure.set_valign(gtk::Align::Baseline);
    grid.attach(&figure, 2, row, 1, 1);
    let name = match (&line.path, app.data().contact_at(&line.address)) {
        (Some(path), _) => {
            let path = mono_label(path);
            path.set_hexpand(true);
            // On the baseline of its role, as the other values are
            path.set_valign(gtk::Align::Baseline);
            grid.attach(&path, 1, row, 1, 1);
            return row + 1;
        }
        (None, Some(contact)) => escape(&contact.name),
        (None, None) => "<span alpha=\"58%\">Not in the address book</span>".into(),
    };
    let name = markup(&name, &[]);
    name.set_wrap(true);
    name.set_wrap_mode(gtk::pango::WrapMode::WordChar);
    name.set_hexpand(true);
    name.set_valign(gtk::Align::Baseline);
    grid.attach(&name, 1, row, 1, 1);
    let address = mono_label(&line.address);
    address.add_css_class("dim-label");
    grid.attach(&address, 1, row + 1, 2, 1);
    row + 2
}
