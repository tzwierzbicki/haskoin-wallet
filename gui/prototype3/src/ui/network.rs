//! A network of the portfolio: the strip of its figures, then three
//! views of it, chosen by an inline view switcher: the ledger of its
//! transactions, its coins and its addresses. On a narrow page, the
//! tables leave out the columns the inspector repeats.

use std::rc::Rc;

use adw::prelude::*;

use super::widgets::{Figure, hbox, spacer, strip, vbox};
use super::{App, View, addresses, coins, table, transactions};
use crate::figures;
use crate::model::Network;

/// A view of a network
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Tab {
    #[default]
    Transactions,
    Coins,
    Addresses,
}

impl Tab {
    const ALL: [Tab; 3] = [Tab::Transactions, Tab::Coins, Tab::Addresses];

    fn name(self) -> &'static str {
        match self {
            Tab::Transactions => "transactions",
            Tab::Coins => "coins",
            Tab::Addresses => "addresses",
        }
    }

    fn title(self) -> &'static str {
        match self {
            Tab::Transactions => "Transactions",
            Tab::Coins => "Coins",
            Tab::Addresses => "Addresses",
        }
    }
}

/// The width of the page, in pixels, below which the coins leave out
/// their paths and tags, and the addresses their tags
pub const TABLES_NARROW: i32 = 920;

/// The view of a tab, and the columns it leaves out on a narrow page
pub struct TabView {
    pub view: View,
    /// Each column that leaves, with the width of the page below which
    /// it leaves
    pub leaving: Vec<(i32, gtk::ColumnViewColumn)>,
}

/// The page of a network: its strip of figures, then its transactions,
/// coins and addresses, one at a time
pub fn page(app: &Rc<App>, network: Network) -> View {
    let search = gtk::SearchEntry::builder()
        .placeholder_text("Search transactions")
        .width_chars(18)
        .valign(gtk::Align::Center)
        .build();
    search.set_tooltip_text(Some("Search by description, tag, address or id (Ctrl+F)"));
    let tabs = [
        transactions::view(app, network, &search),
        coins::view(app, network),
        addresses::view(app, network),
    ];
    let stack = adw::ViewStack::new();
    stack.set_vexpand(true);
    for (tab, tab_view) in Tab::ALL.iter().zip(&tabs) {
        stack.add_titled(&tab_view.view.widget, Some(tab.name()), tab.title());
    }
    let switcher = adw::InlineViewSwitcher::builder().stack(&stack).build();
    let bar = hbox(12);
    bar.add_css_class("view-bar");
    bar.add_css_class("ledger-navigation");
    bar.append(&switcher);
    bar.append(&spacer());
    bar.append(&search);
    let content = vbox(0);
    let figures = network_strip(app, network);
    content.append(&figures);
    content.append(&bar);
    content.append(&stack);
    let leaving: Vec<_> = tabs.iter().flat_map(|t| t.leaving.clone()).collect();
    let table = table::responsive(&content, &leaving);
    // Keep several rows above the fold even on a short laptop window.
    // The column breakpoints apply independently of the available height.
    let bin = adw::BreakpointBin::builder()
        .child(&table)
        .height_request(300)
        .width_request(600)
        .build();
    let short = adw::Breakpoint::new(
        adw::BreakpointCondition::parse("max-height: 430sp").expect("height condition"),
    );
    short.add_setter(&figures, "visible", Some(&false.to_value()));
    bin.add_breakpoint(short);

    let tab = app.ledger.borrow().tab;
    stack.set_visible_child_name(tab.name());
    search.set_visible(tab == Tab::Transactions);
    follow_tab(app, &stack, &search);
    let mut view = View::new(&bin, network.chain());
    let pages = stack.clone();
    view.search = Some(Box::new(move || {
        pages.set_visible_child_name(Tab::Transactions.name());
        search.grab_focus();
    }));
    delegate(&mut view, tabs.map(|t| t.view), stack);
    view
}

/// The tab shown, as one of `Tab::ALL`
fn shown_tab(stack: &adw::ViewStack) -> Tab {
    let name = stack.visible_child_name();
    Tab::ALL
        .into_iter()
        .find(|t| Some(t.name()) == name.as_deref())
        .unwrap_or_default()
}

/// Keep the tab for the next build of the page, show the search on the
/// ledger only, and inspect the row of the tab shown
fn follow_tab(app: &Rc<App>, stack: &adw::ViewStack, search: &gtk::SearchEntry) {
    let (weak, search) = (Rc::downgrade(app), search.clone());
    stack.connect_visible_child_name_notify(move |stack| {
        let Some(app) = weak.upgrade() else { return };
        let tab = shown_tab(stack);
        app.ledger.borrow_mut().tab = tab;
        search.set_visible(tab == Tab::Transactions);
        app.inspect();
    });
}

/// The page inspects and selects through the view of the tab shown
fn delegate(view: &mut View, views: [View; 3], stack: adw::ViewStack) {
    let views = Rc::new(views);
    let index = move || {
        Tab::ALL
            .iter()
            .position(|t| *t == shown_tab(&stack))
            .unwrap_or(0)
    };
    let (inspect, selected, select) = (views.clone(), views.clone(), views);
    let shown = Rc::new(index);
    let again = shown.clone();
    view.inspect = Box::new(move || (inspect[shown()].inspect)());
    view.selected = Box::new(move || (selected[again()].selected)());
    view.select = Box::new(move |key| select.iter().any(|v| (v.select)(key)));
}

/// Total, Spendable, Unspendable, Coins
fn network_strip(app: &App, network: Network) -> gtk::Box {
    let balance = figures::balance(&app.portfolio(), network);
    let unit = app.unit();
    let strip = strip(vec![
        Figure::amount("Total", balance.total, unit, network),
        Figure::amount("Spendable", balance.spendable, unit, network),
        Figure::amount("Unspendable", balance.unspendable(), unit, network),
        Figure::count("Coins", balance.coins),
    ]);
    strip.add_css_class("ledger-figures");
    strip
}
