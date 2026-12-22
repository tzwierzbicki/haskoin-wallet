//! The portfolio switcher: the button at the top of the navigation that
//! names the active portfolio and its wallet, and its popover, a table of
//! every portfolio of every wallet with its totals.

use std::rc::{Rc, Weak};

use adw::prelude::*;

use super::App;
use super::table::escape;
use super::widgets::{hbox, label, logo, markup, vbox};
use crate::figures;
use crate::format;
use crate::model::{Active, Network, Portfolio, Unit};

/// The widths of the columns of the table: the mark of the active
/// portfolio, its name, its description, then a total for each network
const WIDTHS: [i32; 5] = [22, 96, 150, 104, 104];

/// The button at the top of the navigation, and its popover: a table of
/// the portfolios by wallet, with their totals
pub struct Switcher {
    pub button: gtk::MenuButton,
    name: gtk::Label,
    detail: gtk::Label,
    rows: gtk::ListBox,
    app: Weak<App>,
}

impl Switcher {
    /// The switcher; `refresh` fills it
    pub fn new(app: &Rc<App>) -> Switcher {
        let name = label("", &["heading"]);
        let detail = label("", &["caption", "dim-label"]);
        detail.set_ellipsize(gtk::pango::EllipsizeMode::End);
        let text = vbox(0);
        text.set_valign(gtk::Align::Center);
        text.set_hexpand(true);
        text.append(&name);
        text.append(&detail);
        let content = hbox(10);
        content.append(&logo(3));
        content.append(&text);
        content.append(&gtk::Image::from_icon_name("pan-down-symbolic"));

        let rows = gtk::ListBox::new();
        rows.set_selection_mode(gtk::SelectionMode::None);
        rows.add_css_class("switcher-table");
        let body = vbox(8);
        body.add_css_class("switcher-body");
        body.append(&label("Portfolios", &["heading"]));
        body.append(&rows);
        let popover = gtk::Popover::builder().child(&body).build();
        popover.add_css_class("switcher-popover");
        let button = gtk::MenuButton::builder()
            .child(&content)
            .popover(&popover)
            .tooltip_text("Switch Portfolio (Ctrl+P)")
            .build();
        button.add_css_class("flat");
        button.add_css_class("switcher");
        let weak = Rc::downgrade(app);
        let menu = button.downgrade();
        rows.connect_row_activated(move |_, row| {
            let choice = row.widget_name();
            let (Some(app), Some((w, p))) = (weak.upgrade(), choice.split_once(':')) else {
                return;
            };
            if let Some(menu) = menu.upgrade() {
                menu.popdown();
            }
            let (Ok(wallet), Ok(portfolio)) = (w.parse(), p.parse()) else {
                return;
            };
            app.switch_portfolio(Active { wallet, portfolio });
        });
        Switcher {
            button,
            name,
            detail,
            rows,
            app: Rc::downgrade(app),
        }
    }

    /// Show the active portfolio, and the portfolios as they are now
    pub fn refresh(&self, app: &App) {
        let active = app.active();
        {
            let data = app.data();
            let (wallet, portfolio) = (data.wallet(active), data.portfolio(active));
            // The portfolio and its wallet on the first line, its
            // description on the second: the line that is cut, if any
            self.name.set_markup(&format!(
                "{}  <span weight=\"400\" alpha=\"58%\">{}</span>",
                escape(&portfolio.name),
                escape(&wallet.name)
            ));
            let detail = portfolio.description.as_deref().unwrap_or("No description");
            self.detail.set_text(detail);
        }
        while let Some(child) = self.rows.first_child() {
            self.rows.remove(&child);
        }
        if self.app.upgrade().is_some() {
            self.add_rows(app);
        }
    }

    /// The titles of the columns, then for each wallet a heading and a
    /// row for each of its portfolios
    fn add_rows(&self, app: &App) {
        let titles = ["", "Portfolio", "Description", "Bitcoin", "Bitcoin Cash"];
        let titles = line(titles, &["caption-heading", "dim-label"]);
        self.rows.append(&static_row(&titles));
        let data = app.data();
        for (w, wallet) in data.wallets.iter().enumerate() {
            let heading = hbox(8);
            heading.append(&label(&wallet.name, &["heading"]));
            let mut about = format!("fingerprint {}", wallet.fingerprint);
            if let Some(description) = &wallet.description {
                about.push_str(&format!(" · {description}"));
            }
            heading.append(&label(&about, &["caption", "dim-label"]));
            heading.add_css_class("switcher-wallet");
            self.rows.append(&static_row(&heading));
            for (p, portfolio) in wallet.portfolios.iter().enumerate() {
                let choice = Active {
                    wallet: w,
                    portfolio: p,
                };
                let row = portfolio_row(portfolio, choice == app.active(), app.unit());
                row.set_widget_name(&format!("{w}:{p}"));
                self.rows.append(&row);
            }
        }
    }
}

fn static_row(child: &impl IsA<gtk::Widget>) -> gtk::ListBoxRow {
    gtk::ListBoxRow::builder()
        .child(child)
        .activatable(false)
        .selectable(false)
        .build()
}

/// A line of cells of markup, of the widths of the table; the totals are
/// aligned at the right
fn line(cells: [&str; 5], classes: &[&str]) -> gtk::Box {
    let line = hbox(0);
    for (i, (text, width)) in cells.into_iter().zip(WIDTHS).enumerate() {
        let cell = markup(text, classes);
        cell.set_width_request(width);
        cell.set_ellipsize(gtk::pango::EllipsizeMode::End);
        if i >= 3 {
            cell.set_xalign(1.0);
        }
        line.append(&cell);
    }
    line
}

fn portfolio_row(portfolio: &Portfolio, active: bool, unit: Unit) -> gtk::ListBoxRow {
    let total = |network: Network| {
        if portfolio.networks.contains(&network) {
            let sat = figures::balance(portfolio, network).total;
            format::figure_markup(sat, unit)
        } else {
            "—".to_string()
        }
    };
    let mark = if active { "✓" } else { "" };
    let description = portfolio.description.clone().unwrap_or_default();
    let description = super::table::escape(&description);
    let name = super::table::escape(&portfolio.name);
    let (btc, bch) = (total(Network::Btc), total(Network::Bch));
    let cells = line([mark, &name, &description, &btc, &bch], &["numeric"]);
    if let Some(description) = cells
        .first_child()
        .and_then(|c| c.next_sibling())
        .and_then(|c| c.next_sibling())
    {
        description.add_css_class("dim-label");
    }
    gtk::ListBoxRow::builder()
        .child(&cells)
        .activatable(true)
        .build()
}
