//! The sidebar: the portfolio switcher at the top, the pages, and the sync
//! at the bottom.

use std::rc::{Rc, Weak};

use adw::prelude::*;
use gtk::gio;

use super::sync::SyncBar;
use super::widgets::{hbox, label, logo, vbox};
use super::{App, Page};
use crate::format;
use crate::model::{Active, Network};

pub struct Sidebar {
    pub widget: adw::ToolbarView,
    list: gtk::ListBox,
    rows: Vec<(Page, gtk::ListBoxRow)>,
    /// The count of pending transactions, beside Activity
    badge: gtk::Label,
    switcher: Switcher,
    pub sync: Rc<SyncBar>,
}

/// The button that names the active portfolio, and its popover that lists
/// every portfolio of every wallet
pub struct Switcher {
    pub button: gtk::MenuButton,
    name: gtk::Label,
    detail: gtk::Label,
    choices: gtk::Box,
    app: Weak<App>,
}

impl Sidebar {
    pub fn new(app: &Rc<App>, menu: gio::Menu) -> Sidebar {
        let header = adw::HeaderBar::new();
        header.set_title_widget(Some(&adw::WindowTitle::new("Haskoin Wallet", "")));
        let menu_button = gtk::MenuButton::builder()
            .icon_name("open-menu-symbolic")
            .menu_model(&menu)
            .primary(true)
            .tooltip_text("Main Menu")
            .build();
        header.pack_end(&menu_button);

        let switcher = Switcher::new(app);
        let badge = label("", &["badge", "numeric"]);
        let list = gtk::ListBox::new();
        list.add_css_class("navigation-sidebar");
        let rows: Vec<(Page, gtk::ListBoxRow)> = Page::ALL
            .iter()
            .map(|&page| {
                (
                    page,
                    page_row(page, (page == Page::Activity).then_some(&badge)),
                )
            })
            .collect();
        for (_, row) in &rows {
            list.append(row);
        }
        let weak = Rc::downgrade(app);
        let pages: Vec<Page> = rows.iter().map(|(page, _)| *page).collect();
        list.connect_row_activated(move |_, row| {
            if let Some(app) = weak.upgrade() {
                app.show(pages[row.index() as usize]);
            }
        });

        let body = vbox(6);
        body.append(&switcher.button);
        body.append(&list);
        let scrolled = gtk::ScrolledWindow::builder()
            .hscrollbar_policy(gtk::PolicyType::Never)
            .vexpand(true)
            .child(&body)
            .build();
        let sync = SyncBar::new(app);
        let widget = adw::ToolbarView::new();
        widget.add_top_bar(&header);
        widget.set_content(Some(&scrolled));
        widget.add_bottom_bar(&sync.widget);

        let sidebar = Sidebar {
            widget,
            list,
            rows,
            badge,
            switcher,
            sync,
        };
        sidebar.refresh();
        sidebar
    }

    pub fn select(&self, page: Page) {
        if let Some((_, row)) = self.rows.iter().find(|(p, _)| *p == page) {
            self.list.select_row(Some(row));
        }
    }

    pub fn refresh(&self) {
        self.switcher.refresh();
        self.sync.refresh();
        let Some(app) = self.switcher.app.upgrade() else {
            return;
        };
        let pending = app
            .portfolio()
            .transactions
            .iter()
            .filter(|tx| tx.status.is_pending())
            .count();
        self.badge.set_text(&pending.to_string());
        self.badge.set_visible(pending > 0);
    }

    pub fn switcher_button(&self) -> &gtk::MenuButton {
        &self.switcher.button
    }
}

fn page_row(page: Page, badge: Option<&gtk::Label>) -> gtk::ListBoxRow {
    let content = hbox(12);
    content.append(&gtk::Image::from_icon_name(page.icon()));
    let title = label(page.title(), &[]);
    title.set_hexpand(true);
    content.append(&title);
    if let Some(badge) = badge {
        badge.set_valign(gtk::Align::Center);
        content.append(badge);
    }
    gtk::ListBoxRow::builder().child(&content).build()
}

impl Switcher {
    fn new(app: &Rc<App>) -> Switcher {
        let name = label("", &["heading"]);
        let detail = label("", &["caption", "dim-label"]);
        detail.set_ellipsize(gtk::pango::EllipsizeMode::End);
        let text = vbox(2);
        text.set_hexpand(true);
        text.append(&name);
        text.append(&detail);
        let content = hbox(12);
        content.append(&logo(5));
        content.append(&text);
        content.append(&gtk::Image::from_icon_name("pan-down-symbolic"));

        let choices = vbox(4);
        choices.set_margin_top(6);
        choices.set_margin_bottom(6);
        choices.set_margin_start(6);
        choices.set_margin_end(6);
        let popover = gtk::Popover::builder().child(&choices).build();
        popover.add_css_class("switcher-popover");
        let button = gtk::MenuButton::builder()
            .child(&content)
            .popover(&popover)
            .tooltip_text("Switch to Another Portfolio")
            .build();
        button.add_css_class("flat");
        button.add_css_class("switcher");
        Switcher {
            button,
            name,
            detail,
            choices,
            app: Rc::downgrade(app),
        }
    }

    fn refresh(&self) {
        let Some(app) = self.app.upgrade() else {
            return;
        };
        let active = app.active();
        {
            let data = app.data();
            let (wallet, portfolio) = (data.wallet(active), data.portfolio(active));
            self.name.set_text(&portfolio.name);
            let detail = match &portfolio.description {
                Some(description) => format!("{description} · {}", wallet.name),
                None => wallet.name.clone(),
            };
            self.detail.set_text(&detail);
        }
        while let Some(child) = self.choices.first_child() {
            self.choices.remove(&child);
        }
        self.add_choices(&app);
    }

    /// A heading for each wallet, then a button for each of its portfolios
    fn add_choices(&self, app: &Rc<App>) {
        let data = app.data();
        for (w, wallet) in data.wallets.iter().enumerate() {
            let heading = hbox(8);
            heading.set_margin_top(if w == 0 { 4 } else { 12 });
            heading.set_margin_start(8);
            heading.append(&label(&wallet.name, &["heading"]));
            heading.append(&label(
                &format!("fingerprint {}", wallet.fingerprint),
                &["caption", "dim-label"],
            ));
            self.choices.append(&heading);
            if let Some(description) = &wallet.description {
                let description = label(&format!("“{description}”"), &["caption", "dim-label"]);
                description.set_margin_start(8);
                self.choices.append(&description);
            }
            for (p, portfolio) in wallet.portfolios.iter().enumerate() {
                let choice = Active {
                    wallet: w,
                    portfolio: p,
                };
                let held: Vec<String> = Network::ALL
                    .iter()
                    .filter(|n| portfolio.networks.contains(n))
                    .map(|&n| format::amount(portfolio.holdings(n).total, app.unit(), n))
                    .collect();
                let summary = if held.is_empty() {
                    "no addresses yet".to_string()
                } else {
                    held.join(" · ")
                };
                self.choices.append(&self.choice(
                    app,
                    choice,
                    &portfolio.name,
                    portfolio.description.as_deref(),
                    &summary,
                ));
            }
        }
    }

    fn choice(
        &self,
        app: &Rc<App>,
        choice: Active,
        name: &str,
        description: Option<&str>,
        summary: &str,
    ) -> gtk::Button {
        let title = hbox(6);
        title.append(&label(name, &["heading"]));
        if let Some(description) = description {
            title.append(&label(&format!("“{description}”"), &["dim-label"]));
        }
        let text = vbox(2);
        text.set_hexpand(true);
        text.append(&title);
        text.append(&label(summary, &["caption", "numeric", "dim-label"]));
        let check = gtk::Image::from_icon_name("object-select-symbolic");
        check.set_opacity(if choice == app.active() { 1.0 } else { 0.0 });
        let content = hbox(12);
        content.append(&text);
        content.append(&check);
        let button = gtk::Button::builder().child(&content).build();
        button.add_css_class("flat");
        button.add_css_class("portfolio-choice");
        let (weak, menu) = (Rc::downgrade(app), self.button.downgrade());
        button.connect_clicked(move |_| {
            if let Some(menu) = menu.upgrade() {
                menu.popdown();
            }
            if let Some(app) = weak.upgrade() {
                app.switch_portfolio(choice);
                let name = app.portfolio().name.clone();
                let wallet = app.data().wallet(choice).name.clone();
                app.toast(&format!("The active portfolio is {name} of {wallet}"));
            }
        });
        button
    }
}
