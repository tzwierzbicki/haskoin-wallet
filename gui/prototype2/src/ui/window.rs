//! The window: the navigation at the left, the page in the middle, the
//! inspector at the right, and the status bar across the bottom. On a
//! narrow window the side panes fold, and slide over the page when asked
//! for. The actions of the window and their shortcuts are here too.

use std::cell::{Cell, OnceCell, RefCell};
use std::rc::Rc;

use adw::prelude::*;
use gtk::{gio, glib};

use super::inspector::Inspector;
use super::widgets::{button, label};
use super::{
    App, LedgerState, Page, View, about, navigation, preferences, receive, shortcuts, status,
    transaction,
};
use crate::mock;
use crate::model::{Active, Unit};

/// The panes of the window around the page
pub struct Panes {
    nav: adw::OverlaySplitView,
    details: adw::OverlaySplitView,
    title: gtk::Label,
    content: adw::Bin,
    /// The main button of the header bar, hidden on its own page
    new_payment: gtk::Button,
    pub inspector: Inspector,
}

impl Panes {
    /// Put a page in the content pane, under its title. New Payment…
    /// leaves the header bar while its page is shown.
    pub fn show_page(&self, page: Page, view: &View) {
        self.title.set_text(&view.title);
        self.content.set_child(Some(&view.widget));
        self.new_payment
            .set_visible(!matches!(page, Page::Payment(_)));
    }

    /// On a narrow window, the navigation slides away once a page is chosen
    pub fn fold_navigation(&self) {
        if self.nav.is_collapsed() {
            self.nav.set_show_sidebar(false);
        }
    }

    /// Open the inspector
    pub fn reveal_inspector(&self) {
        self.details.set_show_sidebar(true);
    }

    /// Close the inspector while it lies over the page, as on a narrow
    /// window
    pub fn fold_inspector(&self) {
        if self.details.is_collapsed() {
            self.details.set_show_sidebar(false);
        }
    }
}

/// Build the window and the app on the invented data, on the summary
pub fn build(application: &adw::Application) -> Rc<App> {
    let window = adw::ApplicationWindow::builder()
        .application(application)
        .title("Haskoin Wallet")
        .default_width(1320)
        .default_height(840)
        .width_request(640)
        .height_request(480)
        .build();
    let (panes, header) = panes();
    let toasts = adw::ToastOverlay::new();
    let app = Rc::new(App {
        window,
        toasts,
        switch_toast: RefCell::new(None),
        panes,
        data: RefCell::new(mock::data()),
        active: Cell::new(Active {
            wallet: 0,
            portfolio: 0,
        }),
        unit: Cell::new(Unit::Coin),
        page: Cell::new(Page::Summary),
        view: RefCell::new(None),
        ledger: RefCell::new(LedgerState::default()),
        navigation: OnceCell::new(),
        status: OnceCell::new(),
        selected_tx: RefCell::new(None),
    });
    let navigation = navigation::Navigation::new(&app);
    app.panes.nav.set_sidebar(Some(&navigation.widget));
    let _ = app.navigation.set(navigation);
    let status = status::StatusBar::new(&app);
    let body = gtk::Box::new(gtk::Orientation::Vertical, 0);
    body.append(&app.panes.nav);
    body.append(&status.widget);
    let _ = app.status.set(status);
    app.toasts.set_child(Some(&body));
    app.window.set_content(Some(&app.toasts));
    add_header_buttons(&app, &header);
    fold_when_narrow(&app);
    add_actions(&app);
    app.show(Page::Summary);
    // The signals of the screens hold the app weakly: the window holds it
    // for as long as the window lives
    let keep = app.clone();
    app.window.connect_destroy(move |_| {
        let _ = &keep;
    });
    app
}

/// The three panes, and the header bar of the middle one, which starts
/// with a toggle of the navigation while it is folded
fn panes() -> (Panes, adw::HeaderBar) {
    let title = label("", &["heading", "page-title"]);
    let header = adw::HeaderBar::new();
    header.set_title_widget(Some(&adw::Bin::new()));
    let nav_toggle = gtk::ToggleButton::builder()
        .icon_name("sidebar-show-symbolic")
        .tooltip_text("Show the Navigation (F9)")
        .build();
    header.pack_start(&nav_toggle);
    header.pack_start(&title);
    let content = adw::Bin::new();
    let page = adw::ToolbarView::new();
    page.add_top_bar(&header);
    page.set_content(Some(&content));
    page.add_css_class("content-pane");

    let inspector = Inspector::new();
    let details = adw::OverlaySplitView::builder()
        .sidebar_position(gtk::PackType::End)
        .min_sidebar_width(300.0)
        .max_sidebar_width(320.0)
        .sidebar_width_fraction(0.3)
        .content(&page)
        .sidebar(&inspector.widget)
        .build();
    let nav = adw::OverlaySplitView::builder()
        .min_sidebar_width(220.0)
        .max_sidebar_width(230.0)
        .sidebar_width_fraction(0.18)
        .content(&details)
        .vexpand(true)
        .build();
    nav.bind_property("show-sidebar", &nav_toggle, "active")
        .bidirectional()
        .sync_create()
        .build();
    nav.bind_property("collapsed", &nav_toggle, "visible")
        .sync_create()
        .build();
    let close = inspector.close.clone();
    let weak = details.downgrade();
    close.connect_clicked(move |_| {
        if let Some(details) = weak.upgrade() {
            details.set_show_sidebar(false);
        }
    });
    let new_payment = button("New Payment…", &["suggested-action"]);
    new_payment.set_action_name(Some("win.new-payment"));
    new_payment.set_tooltip_text(Some("Pay from this network (Ctrl+N)"));
    let panes = Panes {
        nav,
        details,
        title,
        content,
        new_payment,
        inspector,
    };
    (panes, header)
}

/// The actions at the end of the header bar, and the inspector toggle
/// while the inspector is closed
fn add_header_buttons(app: &Rc<App>, header: &adw::HeaderBar) {
    let details_toggle = gtk::Button::builder()
        .icon_name("sidebar-show-right-symbolic")
        .tooltip_text("Show the Details (Ctrl+I)")
        .action_name("win.inspector")
        .build();
    app.panes
        .details
        .bind_property("show-sidebar", &details_toggle, "visible")
        .invert_boolean()
        .sync_create()
        .build();
    let menu = gtk::MenuButton::builder()
        .icon_name("open-menu-symbolic")
        .menu_model(&primary_menu())
        .primary(true)
        .tooltip_text("Main Menu (F10)")
        .build();
    // Flat, as GNOME header bars have them: New Payment… is the one
    // button with a fill
    let receive = button("Receive…", &["flat"]);
    receive.set_action_name(Some("win.receive"));
    receive.set_tooltip_text(Some("Give out a new address (Ctrl+R)"));
    let sync = button("Sync", &["flat"]);
    sync.set_action_name(Some("win.sync"));
    sync.set_tooltip_text(Some("Sync every portfolio with its server (F5)"));
    for widget in [
        details_toggle.upcast_ref::<gtk::Widget>(),
        menu.upcast_ref(),
        app.panes.new_payment.upcast_ref(),
        receive.upcast_ref(),
        sync.upcast_ref(),
    ] {
        header.pack_end(widget);
    }
}

/// The inspector folds below 1280 pixels, and the navigation too below
/// 940. A window applies one breakpoint at a time, the last that fits, so
/// the narrower one folds both panes.
fn fold_when_narrow(app: &App) {
    let fold = |width: &str, panes: &[&adw::OverlaySplitView]| {
        let condition = adw::BreakpointCondition::parse(&format!("max-width: {width}"))
            .expect("a valid condition");
        let breakpoint = adw::Breakpoint::new(condition);
        for pane in panes {
            breakpoint.add_setter(*pane, "collapsed", Some(&true.to_value()));
            breakpoint.add_setter(*pane, "show-sidebar", Some(&false.to_value()));
        }
        app.window.add_breakpoint(breakpoint);
    };
    fold("1280sp", &[&app.panes.details]);
    fold("940sp", &[&app.panes.details, &app.panes.nav]);
}

fn primary_menu() -> gio::Menu {
    let appearance = gio::Menu::new();
    appearance.append(Some("Follow the System"), Some("win.style::system"));
    appearance.append(Some("Light"), Some("win.style::light"));
    appearance.append(Some("Dark"), Some("win.style::dark"));
    let general = gio::Menu::new();
    general.append(Some("Switch Portfolio…"), Some("win.switch-portfolio"));
    general.append(Some("Preferences"), Some("win.preferences"));
    let help = gio::Menu::new();
    help.append(Some("Keyboard Shortcuts"), Some("win.shortcuts"));
    help.append(Some("About Haskoin Wallet"), Some("win.about"));
    let menu = gio::Menu::new();
    menu.append_section(None, &general);
    menu.append_section(Some("Appearance"), &appearance);
    menu.append_section(None, &help);
    menu
}

/// The actions of the window, each with its shortcut
const SHORTCUTS: [(&str, &[&str]); 16] = [
    ("win.new-payment", &["<Control>n"]),
    ("win.receive", &["<Control>r"]),
    ("win.sync", &["F5"]),
    ("win.inspector", &["<Control>i"]),
    ("win.navigation", &["F9"]),
    ("win.search", &["<Control>f"]),
    ("win.switch-portfolio", &["<Control>p"]),
    ("win.preferences", &["<Control>comma"]),
    ("win.shortcuts", &["<Control>question"]),
    ("win.quit", &["<Control>q"]),
    ("win.sign", &["<Control><Shift>s"]),
    ("win.send", &["<Control>Return"]),
    ("win.export", &["<Control>e"]),
    ("win.bump-fee", &["<Control>b"]),
    ("win.delete", &["<Control>Delete"]),
    ("win.summary", &["<Control>1"]),
];

/// The actions on the transaction of the inspector
const TRANSACTION_ACTIONS: [&str; 5] = ["sign", "send", "export", "bump-fee", "delete"];

fn add_actions(app: &Rc<App>) {
    let action = |name: &str, run: fn(&Rc<App>)| {
        let action = gio::SimpleAction::new(name, None);
        let weak = Rc::downgrade(app);
        action.connect_activate(move |_, _| {
            if let Some(app) = weak.upgrade() {
                run(&app);
            }
        });
        app.window.add_action(&action);
    };
    action("new-payment", |app| {
        if let Some(network) = app.payment_network() {
            app.show(Page::Payment(network));
        }
    });
    action("receive", receive::present);
    action("sync", App::sync);
    action("inspector", |app| {
        let details = &app.panes.details;
        details.set_show_sidebar(!details.shows_sidebar());
    });
    action("navigation", |app| {
        let nav = &app.panes.nav;
        nav.set_show_sidebar(!nav.shows_sidebar());
    });
    action("search", |app| app.focus_search());
    action("switch-portfolio", |app| {
        if let Some(navigation) = app.navigation.get() {
            navigation.open_switcher();
        }
    });
    action("summary", |app| app.show(Page::Summary));
    action("preferences", preferences::present);
    action("shortcuts", shortcuts::present);
    action("about", about::present);
    action("quit", |app| app.window.close());
    action("sign", |app| with_selected_tx(app, transaction::sign));
    action("send", |app| {
        with_selected_tx(app, transaction::send_signed)
    });
    action("export", |app| with_selected_tx(app, transaction::export));
    action("bump-fee", |app| {
        with_selected_tx(app, transaction::bump_fee)
    });
    action("delete", |app| with_selected_tx(app, transaction::delete));

    let style = gio::SimpleAction::new_stateful(
        "style",
        Some(glib::VariantTy::STRING),
        &"system".to_variant(),
    );
    style.connect_activate(|action, choice| {
        let Some(choice) = choice.and_then(|c| c.get::<String>()) else {
            return;
        };
        set_style(&choice);
        action.set_state(&choice.to_variant());
    });
    app.window.add_action(&style);

    if let Some(application) = app.window.application() {
        for (action, accels) in SHORTCUTS {
            application.set_accels_for_action(action, accels);
        }
    }
    enable_transaction_actions(app);
}

fn with_selected_tx(app: &Rc<App>, run: fn(&Rc<App>, &str)) {
    if let Some(id) = app.selected_tx() {
        run(app, &id);
    }
}

/// Enable the actions that fit the transaction of the inspector
pub fn enable_transaction_actions(app: &App) {
    let fits = app
        .selected_tx()
        .and_then(|id| app.portfolio().transaction(&id).cloned())
        .map(|tx| transaction::actions_for(&tx))
        .unwrap_or_default();
    for name in TRANSACTION_ACTIONS {
        if let Some(action) = app
            .window
            .lookup_action(name)
            .and_downcast::<gio::SimpleAction>()
        {
            action.set_enabled(fits.contains(&name));
        }
    }
}

/// Follow the style of the system, or force light or dark
pub fn set_style(choice: &str) {
    let scheme = match choice {
        "light" => adw::ColorScheme::ForceLight,
        "dark" => adw::ColorScheme::ForceDark,
        _ => adw::ColorScheme::Default,
    };
    adw::StyleManager::default().set_color_scheme(scheme);
}
