//! The screens. `App` holds what they share: the data, the active
//! portfolio, the unit of the amounts, the page on screen and the
//! inspector beside it. A page is built from the data when it is shown,
//! and built again after the data or the unit changes, so no screen keeps
//! a copy of the data to update.

mod about;
#[path = "../../../prototype2/src/ui/addresses.rs"]
mod addresses;
mod chart;
#[path = "../../../prototype2/src/ui/coins.rs"]
mod coins;
#[path = "../../../prototype2/src/ui/contacts.rs"]
mod contacts;
#[path = "../../../prototype2/src/ui/entries.rs"]
mod entries;
mod inspector;
mod navigation;
mod network;
mod payment;
#[path = "../../../prototype2/src/ui/preferences.rs"]
mod preferences;
#[path = "../../../prototype2/src/ui/receive.rs"]
mod receive;
#[path = "../../../prototype2/src/ui/reports.rs"]
mod reports;
pub mod screenshots;
#[path = "../../../prototype2/src/ui/shortcuts.rs"]
mod shortcuts;
#[path = "../../../prototype2/src/ui/status.rs"]
mod status;
mod summary;
mod switcher;
#[path = "../../../prototype2/src/ui/sync.rs"]
mod sync;
#[path = "../../../prototype2/src/ui/table.rs"]
mod table;
#[path = "../../../prototype2/src/ui/tags.rs"]
mod tags;
mod transaction;
mod transactions;
#[path = "../../../prototype2/src/ui/widgets.rs"]
mod widgets;
mod window;

use std::cell::{Cell, OnceCell, Ref, RefCell};
use std::rc::Rc;

use adw::prelude::*;

use crate::model::{Active, Data, Network, Portfolio, Unit};
use table::Table;

pub use window::build;

/// A page of the content pane
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Page {
    Summary,
    Network(Network),
    /// New Payment, from a network
    Payment(Network),
    Contacts,
    Tags,
    Reports,
}

/// A page as built from the data, with what the app asks of it
pub struct View {
    pub widget: gtk::Widget,
    pub title: String,
    /// Show the details of what is selected in the inspector
    pub inspect: Box<dyn Fn()>,
    /// The key of the selected row, to select it again in a new build
    pub selected: Box<dyn Fn() -> Option<String>>,
    /// Select the row of a key, and say whether there is one
    pub select: Box<dyn Fn(&str) -> bool>,
    /// The search of the page, which Ctrl+F focuses
    pub search: Option<Box<dyn Fn()>>,
    /// Update the page in place after a change of unit, instead of
    /// building it again: a form keeps what was typed in it
    pub update: Option<Box<dyn Fn()>>,
    /// The state of the page, for the screenshot tour that fills it
    pub state: Option<Rc<dyn std::any::Any>>,
}

impl View {
    /// A page that inspects nothing and has no rows to select
    pub fn new(widget: &impl IsA<gtk::Widget>, title: &str) -> View {
        View {
            widget: widget.clone().upcast(),
            title: title.into(),
            inspect: Box::new(|| {}),
            selected: Box::new(|| None),
            select: Box::new(|_| false),
            search: None,
            update: None,
            state: None,
        }
    }

    /// A page of a table whose selected row shows in the inspector.
    /// `key` names a row for `App::select`; `inspect` shows the selected
    /// row, or what stands for none. Enter or a double click on a row
    /// opens the inspector, as on a narrow window, where it is folded.
    pub fn of_table<T: Clone + 'static>(
        app: &Rc<App>,
        table: &Rc<Table<T>>,
        widget: &impl IsA<gtk::Widget>,
        title: &str,
        key: impl Fn(&T) -> String + 'static,
        inspect: impl Fn(&Rc<App>, Option<T>) + 'static,
    ) -> View {
        let (weak, selection) = (Rc::downgrade(app), table.clone());
        let inspect = Rc::new(move || {
            if let Some(app) = weak.upgrade() {
                inspect(&app, selection.selected(T::clone));
            }
        });
        let on_select = inspect.clone();
        table.connect_selected(move || on_select());
        let weak = Rc::downgrade(app);
        table.connect_activated(move || {
            if let Some(app) = weak.upgrade() {
                app.reveal_details();
            }
        });
        let key = Rc::new(key);
        let mut view = View::new(widget, title);
        view.inspect = Box::new(move || inspect());
        let (selected, named) = (table.clone(), key.clone());
        view.selected = Box::new(move || selected.selected(|row| named(row)));
        let select = table.clone();
        view.select = Box::new(move |wanted| select.select_where(|row| key(row) == wanted));
        view
    }
}

/// Which view of a network is shown, and through which filter. It stays
/// when the page is built again, and from one network to the other.
#[derive(Clone, Debug, Default)]
pub struct LedgerState {
    pub tab: network::Tab,
    pub filter: usize,
    pub tag: Option<String>,
    pub query: String,
}

/// The app: its window and panes, the invented data, the active portfolio,
/// the unit, and the page on screen
pub struct App {
    pub window: adw::ApplicationWindow,
    toasts: adw::ToastOverlay,
    /// The toast of the last switch: the next switch replaces it
    switch_toast: RefCell<Option<adw::Toast>>,
    panes: window::Panes,
    data: RefCell<Data>,
    active: Cell<Active>,
    unit: Cell<Unit>,
    page: Cell<Page>,
    view: RefCell<Option<View>>,
    pub ledger: RefCell<LedgerState>,
    compact_rows: Cell<bool>,
    navigation: OnceCell<navigation::Navigation>,
    status: OnceCell<Rc<status::StatusBar>>,
    /// The id of the transaction the inspector shows, for its actions
    selected_tx: RefCell<Option<String>>,
}

impl App {
    /// The invented data, to read
    pub fn data(&self) -> Ref<'_, Data> {
        self.data.borrow()
    }

    /// The active portfolio and its wallet
    pub fn active(&self) -> Active {
        self.active.get()
    }

    /// The active portfolio
    pub fn portfolio(&self) -> Ref<'_, Portfolio> {
        let active = self.active();
        Ref::map(self.data.borrow(), |data| data.portfolio(active))
    }

    /// The unit of the amounts
    pub fn unit(&self) -> Unit {
        self.unit.get()
    }

    /// The page on screen
    pub fn page(&self) -> Page {
        self.page.get()
    }

    /// Change the data, then show it again
    pub fn update(self: &Rc<Self>, change: impl FnOnce(&mut Data)) {
        change(&mut self.data.borrow_mut());
        self.refresh();
    }

    /// Change the active portfolio, then show the change
    pub fn update_portfolio(self: &Rc<Self>, change: impl FnOnce(&mut Portfolio)) {
        let active = self.active();
        self.update(|data| change(data.portfolio_mut(active)));
    }

    /// Show every amount in another unit
    pub fn set_unit(self: &Rc<Self>, unit: Unit) {
        if self.unit.replace(unit) == unit {
            return;
        }
        if let Some(status) = self.status.get() {
            status.show_unit(unit);
        }
        let update = self.view.borrow().as_ref().map(|v| v.update.is_some());
        if update == Some(true) {
            self.refresh_frame();
            if let Some(update) = self.view.borrow().as_ref().and_then(|v| v.update.as_ref()) {
                update();
            }
        } else {
            self.refresh();
        }
    }

    /// Make another portfolio the active one, and say so in a toast
    pub fn switch_portfolio(self: &Rc<Self>, active: Active) {
        self.active.set(active);
        if let Some(navigation) = self.navigation.get() {
            navigation.rebuild(self);
        }
        let page = match self.page() {
            Page::Network(n) | Page::Payment(n) if !self.portfolio().networks.contains(&n) => {
                Page::Summary
            }
            page => page,
        };
        self.show(page);
        let name = format!(
            "{} of {}",
            self.portfolio().name,
            self.data().wallet(active).name
        );
        let toast = adw::Toast::builder()
            .title(format!("The active portfolio is {name}"))
            .use_markup(false)
            .build();
        if let Some(old) = self.switch_toast.replace(Some(toast.clone())) {
            old.dismiss();
        }
        self.toasts.add_toast(toast);
    }

    /// A toast of plain text: it may hold a label or a name
    pub fn toast(&self, title: &str) {
        self.toasts
            .add_toast(adw::Toast::builder().title(title).use_markup(false).build());
    }

    /// A toast with an Undo button
    pub fn toast_with_undo(&self, title: &str, undo: impl Fn() + 'static) {
        let toast = adw::Toast::builder()
            .title(title)
            .use_markup(false)
            .button_label("Undo")
            .build();
        toast.connect_button_clicked(move |_| undo());
        self.toasts.add_toast(toast);
    }

    /// Build a page and show it, with the details of its selection
    pub fn show(self: &Rc<Self>, page: Page) {
        if self.page.replace(page) != page {
            self.panes.fold_inspector();
        }
        self.panes
            .new_payment_available(self.payment_network().is_some());
        let view = self.build_page(page);
        self.panes.show_page(page, &view);
        *self.view.borrow_mut() = Some(view);
        if let Some(navigation) = self.navigation.get() {
            navigation.select(page);
        }
        // The unit of the status bar names the coin of the page
        if let Some(status) = self.status.get() {
            status.refresh();
        }
        self.panes.fold_navigation();
        self.inspect();
    }

    /// Build the page on screen again from the data, on the same row
    pub fn refresh(self: &Rc<Self>) {
        self.refresh_frame();
        let key = self.view.borrow().as_ref().and_then(|v| (v.selected)());
        self.show(self.page());
        if let Some(key) = key {
            self.select(&key);
        }
    }

    /// The parts around the page: the totals of the navigation, the sync
    fn refresh_frame(self: &Rc<Self>) {
        if let Some(navigation) = self.navigation.get() {
            navigation.refresh(self);
        }
        if let Some(status) = self.status.get() {
            status.refresh();
        }
    }

    /// Select a row of the page by its key, and show its details
    pub fn select(&self, key: &str) -> bool {
        let found = self.view.borrow().as_ref().is_some_and(|v| (v.select)(key));
        self.inspect();
        found
    }

    /// Show the details of the selection of the page in the inspector
    pub fn inspect(&self) {
        if let Some(view) = self.view.borrow().as_ref() {
            (view.inspect)();
        }
    }

    /// Put the details of something in the inspector, with the actions
    /// that fit it at its bottom
    pub fn show_details(&self, title: &str, body: &impl IsA<gtk::Widget>, actions: &[gtk::Button]) {
        self.panes.inspector.show(title, body, actions);
    }

    /// Open the inspector, as a click on a row does on a narrow window
    pub fn reveal_details(&self) {
        self.panes.reveal_inspector();
    }

    /// The transaction whose actions the shortcuts run
    pub fn set_selected_tx(&self, id: Option<&str>) {
        *self.selected_tx.borrow_mut() = id.map(Into::into);
        window::enable_transaction_actions(self);
    }

    /// The transaction whose actions the shortcuts run
    pub fn selected_tx(&self) -> Option<String> {
        self.selected_tx.borrow().clone()
    }

    /// The state of the page on screen, as the page shares it
    pub fn page_state(&self) -> Option<Rc<dyn std::any::Any>> {
        self.view.borrow().as_ref().and_then(|v| v.state.clone())
    }

    /// Focus the search of the page, if it has one
    pub fn focus_search(&self) {
        if let Some(search) = self.view.borrow().as_ref().and_then(|v| v.search.as_ref()) {
            self.panes.fold_inspector();
            search();
        }
    }

    /// Run a sync, as the button Sync does
    pub fn sync(self: &Rc<Self>) {
        if let Some(status) = self.status.get() {
            sync::start(self, status);
        }
    }

    fn build_page(self: &Rc<Self>, page: Page) -> View {
        match page {
            Page::Summary => summary::page(self),
            Page::Network(network) => network::page(self, network),
            Page::Payment(network) => payment::page(self, network),
            Page::Contacts => contacts::page(self),
            Page::Tags => tags::page(self),
            Page::Reports => reports::page(self),
        }
    }

    /// The network New Payment pays from: the one on screen, else the
    /// first of the portfolio
    pub fn payment_network(&self) -> Option<Network> {
        match self.page() {
            Page::Network(n) | Page::Payment(n) => Some(n),
            _ => self.portfolio().networks.first().copied(),
        }
    }
}
