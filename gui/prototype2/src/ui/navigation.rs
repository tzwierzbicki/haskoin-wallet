//! The navigation, the pane at the left: the active portfolio at the top,
//! which opens the portfolio switcher, then the summary, the networks of
//! the portfolio, each with its total, and the records.

use std::cell::RefCell;
use std::rc::Rc;

use adw::prelude::*;

use super::switcher::Switcher;
use super::widgets::{hbox, label, logo, markup, network_icon, vbox};
use super::{App, Page};
use crate::figures;
use crate::format;
use crate::model::Network;

/// The pane at the left: the portfolio switcher, then the pages
pub struct Navigation {
    pub widget: adw::ToolbarView,
    sidebar: adw::Sidebar,
    /// The page of each item, in the order of the items
    pages: Rc<RefCell<Vec<Page>>>,
    /// The label of the total of each network
    totals: RefCell<Vec<(Network, gtk::Label)>>,
    switcher: Switcher,
}

impl Navigation {
    /// The navigation of the active portfolio
    pub fn new(app: &Rc<App>) -> Navigation {
        let switcher = Switcher::new(app);
        let header = adw::HeaderBar::new();
        let brand = hbox(11);
        brand.add_css_class("brand");
        brand.append(&logo(3));
        brand.append(&label("Haskoin Wallet", &["heading"]));
        header.set_title_widget(Some(&adw::Bin::new()));
        header.pack_start(&brand);
        let sidebar = adw::Sidebar::new();
        sidebar.set_vexpand(true);
        let content = vbox(0);
        content.append(&switcher.button);
        content.append(&sidebar);
        let widget = adw::ToolbarView::new();
        widget.add_top_bar(&header);
        widget.set_content(Some(&content));
        widget.add_bottom_bar(&utilities());
        widget.add_css_class("navigation");
        let pages = Rc::new(RefCell::new(Vec::new()));
        let (weak, chosen) = (Rc::downgrade(app), pages.clone());
        sidebar.connect_activated(move |_, index| {
            let page = chosen.borrow().get(index as usize).copied();
            if let (Some(app), Some(page)) = (weak.upgrade(), page) {
                app.show(page);
            }
        });
        let navigation = Navigation {
            widget,
            sidebar,
            pages,
            totals: RefCell::new(Vec::new()),
            switcher,
        };
        navigation.rebuild(app);
        navigation
    }

    /// The items for the networks of the active portfolio
    pub fn rebuild(&self, app: &Rc<App>) {
        self.sidebar.remove_all();
        let mut pages = vec![Page::Summary];
        let overview = adw::SidebarSection::new();
        overview.append(item("Summary", "view-grid-symbolic"));
        self.sidebar.append(overview.clone());

        let networks = adw::SidebarSection::new();
        networks.set_title(Some("Networks"));
        let mut totals = Vec::new();
        for &network in &app.portfolio().networks {
            let total = markup("", &["numeric", "nav-total"]);
            let item = adw::SidebarItem::new(network.chain());
            item.set_icon_paintable(Some(&network_icon(network)));
            item.set_suffix(Some(&total));
            networks.append(item);
            totals.push((network, total));
            pages.push(Page::Network(network));
        }
        if !totals.is_empty() {
            self.sidebar.append(networks);
        }

        let records = adw::SidebarSection::new();
        records.set_title(Some("Records"));
        for (title, icon, page) in [
            ("Contacts", "system-users-symbolic", Page::Contacts),
            ("Tags", "user-bookmarks-symbolic", Page::Tags),
            ("Reports", "x-office-spreadsheet-symbolic", Page::Reports),
        ] {
            records.append(item(title, icon));
            pages.push(page);
        }
        self.sidebar.append(records);
        *self.pages.borrow_mut() = pages;
        *self.totals.borrow_mut() = totals;
        self.refresh(app);
    }

    /// The totals of the networks and the name of the portfolio
    pub fn refresh(&self, app: &App) {
        let portfolio = app.portfolio();
        for (network, label) in self.totals.borrow().iter() {
            let total = figures::balance(&portfolio, *network).total;
            label.set_markup(&format::figure_markup(total, app.unit()));
        }
        drop(portfolio);
        self.switcher.refresh(app);
    }

    /// Mark the item of a page. New Payment is under the network it pays
    /// from.
    pub fn select(&self, page: Page) {
        let item_page = match page {
            Page::Payment(network) => Page::Network(network),
            page => page,
        };
        if let Some(index) = self.pages.borrow().iter().position(|p| *p == item_page) {
            self.sidebar.set_selected(index as u32);
        }
    }

    /// Open the portfolio switcher, as Ctrl+P does
    pub fn open_switcher(&self) {
        self.switcher.button.popup();
    }

    /// The button of the portfolio switcher, for the screenshot tour
    pub fn switcher_button(&self) -> &gtk::MenuButton {
        &self.switcher.button
    }
}

fn item(title: &str, icon: &str) -> adw::SidebarItem {
    adw::SidebarItem::builder()
        .title(title)
        .icon_name(icon)
        .build()
}

fn utilities() -> gtk::Box {
    let actions = vbox(2);
    actions.add_css_class("utilities");
    for (icon, text, action, shortcut) in [
        (
            "preferences-system-symbolic",
            "Preferences",
            "win.preferences",
            "Ctrl+,",
        ),
        (
            "input-keyboard-symbolic",
            "Keyboard Shortcuts",
            "win.shortcuts",
            "Ctrl+?",
        ),
    ] {
        let content = hbox(10);
        content.append(&gtk::Image::from_icon_name(icon));
        content.append(&label(text, &[]));
        let button = gtk::Button::builder()
            .child(&content)
            .css_classes(["flat"])
            .build();
        button.set_action_name(Some(action));
        button.set_tooltip_text(Some(shortcut));
        actions.append(&button);
    }
    actions
}
