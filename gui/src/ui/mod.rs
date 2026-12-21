//! The screens. `App` holds what they share: the data, the active
//! portfolio, the unit of the amounts, and the navigation. Each page is
//! built from the data when it is shown, and built again after the data
//! changes, so no screen keeps a copy of the data to update.

mod about;
mod activity;
mod coins;
mod contacts;
mod overview;
mod preferences;
mod receive;
pub mod screenshots;
mod send;
mod sidebar;
mod sync;
mod tags;
mod transaction;
mod widgets;
mod window;

use std::cell::{Cell, Ref, RefCell};
use std::collections::HashMap;
use std::rc::Rc;

use crate::model::{Active, Data, Filter, Portfolio, Unit};

pub use window::build;

/// A page of the sidebar
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Page {
    Overview,
    Activity,
    Send,
    Receive,
    Coins,
    Contacts,
    Tags,
}

impl Page {
    pub const ALL: [Page; 7] = [
        Page::Overview,
        Page::Activity,
        Page::Send,
        Page::Receive,
        Page::Coins,
        Page::Contacts,
        Page::Tags,
    ];

    pub fn title(self) -> &'static str {
        match self {
            Page::Overview => "Overview",
            Page::Activity => "Activity",
            Page::Send => "Send",
            Page::Receive => "Receive",
            Page::Coins => "Coins",
            Page::Contacts => "Contacts",
            Page::Tags => "Tags",
        }
    }

    pub fn icon(self) -> &'static str {
        match self {
            Page::Overview => "go-home-symbolic",
            Page::Activity => "view-list-bullet-symbolic",
            Page::Send => "send-to-symbolic",
            Page::Receive => "network-receive-symbolic",
            Page::Coins => "view-grid-symbolic",
            Page::Contacts => "x-office-address-book-symbolic",
            Page::Tags => "user-bookmarks-symbolic",
        }
    }
}

type Watchers<T> = RefCell<Vec<Box<dyn Fn(T) -> bool>>>;

pub struct App {
    pub window: adw::ApplicationWindow,
    split: adw::NavigationSplitView,
    content: adw::NavigationView,
    toasts: adw::ToastOverlay,
    data: RefCell<Data>,
    active: Cell<Active>,
    unit: Cell<Unit>,
    current: Cell<Page>,
    /// The pages built since the data last changed
    pages: RefCell<HashMap<Page, adw::NavigationPage>>,
    /// Whether the page on screen shows data that has changed since. It is
    /// built again when the details over it close.
    stale: Cell<bool>,
    /// The send flow of the page Send, while it is built
    send: RefCell<Option<Rc<send::Flow>>>,
    /// The parts of the sidebar that follow the app
    sidebar: RefCell<Option<sidebar::Sidebar>>,
    // Each watcher returns false once its widget is gone, and is dropped
    unit_watchers: Watchers<Unit>,
}

impl App {
    pub fn data(&self) -> Ref<'_, Data> {
        self.data.borrow()
    }

    /// Change the data. Each page is built again when it is next shown.
    pub fn update(&self, change: impl FnOnce(&mut Data)) {
        change(&mut self.data.borrow_mut());
        self.pages.borrow_mut().clear();
        self.stale.set(true);
        self.refresh_sidebar();
    }

    /// Build the current page again, after the details over it close
    fn rebuild_if_stale(self: &Rc<Self>) {
        if self.stale.get() {
            self.show(self.current.get());
        }
    }

    pub fn active(&self) -> Active {
        self.active.get()
    }

    pub fn portfolio(&self) -> Ref<'_, Portfolio> {
        let active = self.active();
        Ref::map(self.data.borrow(), |data| data.portfolio(active))
    }

    pub fn update_portfolio(&self, change: impl FnOnce(&mut Portfolio)) {
        let active = self.active();
        self.update(|data| change(data.portfolio_mut(active)));
    }

    pub fn switch_portfolio(self: &Rc<Self>, active: Active) {
        self.active.set(active);
        self.pages.borrow_mut().clear();
        self.refresh_sidebar();
        self.show(self.current.get());
    }

    pub fn unit(&self) -> Unit {
        self.unit.get()
    }

    /// Show every amount in another unit
    pub fn set_unit(&self, unit: Unit) {
        self.unit.set(unit);
        self.unit_watchers.borrow_mut().retain(|watch| watch(unit));
    }

    /// Call `watch` on each change of unit, as long as it returns true
    pub fn watch_unit(&self, watch: impl Fn(Unit) -> bool + 'static) {
        self.unit_watchers.borrow_mut().push(Box::new(watch));
    }

    /// A toast of plain text: it may hold a label or a name
    pub fn toast(&self, title: &str) {
        self.toasts
            .add_toast(adw::Toast::builder().title(title).use_markup(false).build());
    }

    pub fn toast_with_undo(&self, title: &str, undo: impl Fn() + 'static) {
        let toast = adw::Toast::builder()
            .title(title)
            .use_markup(false)
            .button_label("Undo")
            .build();
        toast.connect_button_clicked(move |_| undo());
        self.toasts.add_toast(toast);
    }

    pub fn show(self: &Rc<Self>, page: Page) {
        let built = self.pages.borrow().get(&page).cloned();
        let nav_page = built.unwrap_or_else(|| {
            let nav_page = self.build_page(page);
            self.pages.borrow_mut().insert(page, nav_page.clone());
            nav_page
        });
        self.current.set(page);
        self.stale.set(false);
        self.content.replace(&[nav_page]);
        self.split.set_show_content(true);
        if let Some(sidebar) = self.sidebar.borrow().as_ref() {
            sidebar.select(page);
        }
    }

    /// Show the activity through a filter, as the overview asks for it
    pub fn show_activity(self: &Rc<Self>, filter: Filter) {
        let nav_page = activity::page(self, filter);
        self.pages.borrow_mut().insert(Page::Activity, nav_page);
        self.show(Page::Activity);
    }

    /// Push the details of a transaction over the current page
    pub fn open_transaction(self: &Rc<Self>, id: &str) {
        if let Some(page) = transaction::page(self, id) {
            self.content.push(&page);
        }
    }

    /// Show the data again after a change: close the details, if any, and
    /// build the page under them again
    pub fn reload(self: &Rc<Self>) {
        // Closing the details rebuilds the stale page under them
        if !self.content.pop() {
            self.show(self.current.get());
        }
    }

    /// Run a sync, as the sync row of the sidebar does
    pub fn sync(&self) {
        if let Some(sidebar) = self.sidebar.borrow().as_ref() {
            sidebar.sync.start();
        }
    }

    fn build_page(self: &Rc<Self>, page: Page) -> adw::NavigationPage {
        match page {
            Page::Overview => overview::page(self),
            Page::Activity => activity::page(self, Filter::All),
            Page::Send => {
                let flow = send::Flow::new(self);
                *self.send.borrow_mut() = Some(flow.clone());
                flow.page()
            }
            Page::Receive => receive::page(self),
            Page::Coins => coins::page(self),
            Page::Contacts => contacts::page(self),
            Page::Tags => tags::page(self),
        }
    }

    fn refresh_sidebar(&self) {
        if let Some(sidebar) = self.sidebar.borrow().as_ref() {
            sidebar.refresh();
        }
    }
}
