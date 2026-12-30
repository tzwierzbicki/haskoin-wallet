//! Network transaction history with a searchable register and record inspector.

pub mod addresses;
mod balance;
pub mod coins;
pub mod directory;
mod filters;
mod footer;
mod inspector;
mod navigation;
pub(super) mod record;
mod table;
pub(super) mod tag;
#[cfg(test)]
mod tests;
mod toolbar;
mod totals;

use std::{rc::Rc, sync::Arc};

use adw::prelude::*;
use gtk::glib;
use hw_client::Transaction;

use super::label;
use crate::{
    format::{self, Unit},
    state::directory::Match,
};

use filters::Controls;
use navigation::Sheet;
use toolbar::{Tab, Toolbar};

/// Retain the query and the selected record across a refresh or unit change.
/// Positions alone are unstable as new entries can appear above the selection.
pub struct Register {
    pub edits: Rc<crate::screens::edit::Inline>,
    filters: Rc<Controls>,
    sheet: Sheet,
    inspector_tabs: adw::ToggleGroup,
    network: String,
    rows: Arc<[Transaction]>,
}

fn same_payment(old: &Transaction, new: &Transaction) -> bool {
    crate::state::activity::matches_payment(
        new,
        old.pending.as_ref().map(|p| p.nosighash.as_str()),
        old.txid.as_deref(),
    )
}

impl Register {
    /// Only called on a fresh register. The target position belongs to
    /// the same filter used to resolve the link in the new ledger.
    pub fn follow(&self, selection: &crate::state::activity::Selection) {
        if selection.untagged {
            self.filters.kinds.set_active_name(Some("Untagged"));
        }
        self.inspect(selection.position);
    }

    pub fn inspect(&self, position: u32) {
        self.sheet.inspect(position);
    }

    pub fn selected(&self) -> Option<&Transaction> {
        let item = self
            .sheet
            .selection
            .selected_item()?
            .downcast::<glib::BoxedAnyObject>()
            .ok()?;
        Some(&self.rows[item.borrow::<Row>().index])
    }
}

fn edit_button(label: &str, edit: &str) -> gtk::Button {
    gtk::Button::builder()
        .label(label)
        .action_target(&edit.to_variant())
        .action_name("win.edit")
        .build()
}

/// Build a register for the rows returned by the wallet in their supplied order.
#[cfg(test)]
pub fn view(
    holdings: &hw_client::Network,
    unit: Unit,
    rows: Arc<[Transaction]>,
    previous: Option<Register>,
) -> (gtk::Widget, Register) {
    view_filtered(holdings, unit, rows, previous, None, Default::default())
}

/// Open a fresh register for a contact address or a tag from the directory.
/// Subsequent builds carry its scope through the previous register.
pub fn view_filtered(
    holdings: &hw_client::Network,
    unit: Unit,
    rows: Arc<[Transaction]>,
    previous: Option<Register>,
    initial: Option<&Match>,
    locks: crate::state::TagLocks,
) -> (gtk::Widget, Register) {
    let network = holdings.network.as_str();
    let previous = previous.filter(|old| initial.is_none() && old.network == network);
    let unit_name = format::unit_name(network, unit);
    let filters = Controls::new(
        &rows,
        previous.as_ref().map(|old| old.filters.as_ref()),
        initial,
    );
    let model = filters.model(&rows);
    let selection = select(&model, &rows, previous.as_ref());
    let table = table::columns(&rows, &selection, unit);
    let toolbar = Toolbar::new(holdings, unit, Tab::Transactions, &filters.search);
    let inspector_tabs = inspector::tabs(previous.as_ref().map(|old| &old.inspector_tabs));
    let edits = crate::screens::edit::Inline::new(&holdings.network, locks);
    let inspector = inspector::view(
        &selection,
        rows.clone(),
        unit,
        unit_name,
        &toolbar.close,
        &inspector_tabs,
        edits.clone(),
    );

    let content = gtk::Box::new(gtk::Orientation::Vertical, 0);
    content.append(&toolbar.bar);
    let figures = balance::view(holdings, unit);
    content.append(&figures);
    content.append(&filters.bar());
    content.append(&table::register(&table, &model, Tab::Transactions));
    content.append(&footer::view(&model, &rows, unit, unit_name));
    let old = previous.as_ref().map(|old| &old.sheet);
    let show_details = !rows.is_empty() && old.is_none_or(Sheet::show_details);
    let (view, panes) = layout(&content, &figures, &inspector, show_details);
    let sheet = Sheet {
        panes,
        table,
        selection,
        search: filters.search.clone(),
        focus: inspector_tabs.clone().upcast(),
    };
    sheet.connect(&toolbar, old, Some(&edits));
    let register = Register {
        edits,
        filters,
        sheet,
        inspector_tabs,
        network: network.into(),
        rows,
    };
    if let Some(previous) = previous
        && let Some((old, new)) = previous.selected().zip(register.selected())
        && same_payment(old, new)
    {
        register.sheet.reopen(&previous.sheet);
    }
    (view.upcast(), register)
}

/// Independent breakpoints let short windows hide the balance strip
/// even when the inspector already folds over the table.
fn layout(
    content: &gtk::Box,
    figures: &gtk::Widget,
    inspector: &gtk::Box,
    show_details: bool,
) -> (adw::BreakpointBin, adw::OverlaySplitView) {
    let content = adw::BreakpointBin::builder()
        .child(content)
        // Keep the toolbar at the app's minimum width while Details folds
        // over the list during a resize. The table alone can be narrower.
        .width_request(640)
        .height_request(300)
        .build();
    let short = adw::Breakpoint::new(adw::BreakpointCondition::parse("max-height: 430sp").unwrap());
    short.add_setter(figures, "visible", Some(&false.to_value()));
    content.add_breakpoint(short);
    panes(&content, inspector, show_details)
}

fn panes(
    content: &impl IsA<gtk::Widget>,
    inspector: &gtk::Box,
    show_details: bool,
) -> (adw::BreakpointBin, adw::OverlaySplitView) {
    // Leave room for a BIP44 address and the copy button on one line.
    const DETAILS_WIDTH: i32 = 360;
    let panes = adw::OverlaySplitView::builder()
        .content(content)
        .sidebar(inspector)
        .sidebar_position(gtk::PackType::End)
        .min_sidebar_width(DETAILS_WIDTH.into())
        .max_sidebar_width(DETAILS_WIDTH.into())
        .show_sidebar(show_details)
        .build();

    let view = adw::BreakpointBin::builder()
        .child(&panes)
        .hexpand(true)
        .vexpand(true)
        .width_request(470)
        .height_request(300)
        .css_classes(["transaction-ledger"])
        .build();
    // Keep 650sp for the register. With larger text at the minimum window
    // width, tighten the toolbar so Details still fits when the pane closes.
    for (width, narrow) in [(650 + DETAILS_WIDTH, false), (560, true)] {
        let fold = adw::Breakpoint::new(
            adw::BreakpointCondition::parse(&format!("max-width: {width}sp")).unwrap(),
        );
        fold.add_setter(&panes, "collapsed", Some(&true.to_value()));
        if narrow {
            fold.add_setter(
                &panes,
                "css-classes",
                Some(&["narrow-ledger"].as_slice().to_value()),
            );
        }
        view.add_breakpoint(fold);
    }

    (view, panes)
}

/// Keep search text beside each source index. FilterListModel retains order and
/// lets the selection follow the same item if the current query still matches.
struct Row {
    index: usize,
    search: String,
}

fn select(
    model: &gtk::FilterListModel,
    rows: &[Transaction],
    previous: Option<&Register>,
) -> gtk::SingleSelection {
    let selection = gtk::SingleSelection::builder()
        .model(model)
        .autoselect(true)
        .can_unselect(false)
        .build();
    if let Some(old) = previous.and_then(Register::selected) {
        if let Some(index) = (0..model.n_items())
            .find(|&index| same_payment(old, &rows[table::row_index(model, index)]))
        {
            selection.set_selected(index);
        }
    } else if model.n_items() != 0 {
        selection.set_selected(0);
    }
    selection
}
