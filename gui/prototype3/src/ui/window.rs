//! The window: the navigation at the left, the page in the middle, the
//! inspector at the right, and the status bar across the bottom. On a
//! narrow window the side panes fold, and slide over the page when asked
//! for. The actions of the window and their shortcuts are here too.

use std::cell::{Cell, OnceCell, RefCell};
use std::rc::Rc;

use adw::prelude::*;
use gtk::{gio, glib};

use super::inspector::Inspector;
use super::widgets::{button, hbox, label, logo};
use super::{
    App, LedgerState, Page, View, about, navigation, preferences, receive, shortcuts, status,
    transaction,
};
use crate::mock;
use crate::model::{Active, Unit};

/// Keep the ledger columns in place when the selection changes.
const INSPECTOR_WIDTH: f64 = 340.0;

/// The panes of the window around the page
pub struct Panes {
    header: adw::HeaderBar,
    nav: adw::OverlaySplitView,
    workspace: gtk::Stack,
    overview: adw::Bin,
    details: adw::OverlaySplitView,
    title: gtk::Label,
    content: adw::Bin,
    /// The main button of the header bar, hidden on its own page
    new_payment: gtk::Button,
    details_toggle: gtk::Button,
    pub inspector: Inspector,
}

impl Panes {
    /// Put a page in the content pane, under its title. New Payment
    /// leaves the header bar while its page is shown.
    pub fn show_page(&self, page: Page, view: &View) {
        let overview = page == Page::Summary;
        self.workspace
            .set_visible_child_name(if overview { "overview" } else { "record" });
        self.overview.set_child(overview.then_some(&view.widget));
        self.content.set_child((!overview).then_some(&view.widget));
        self.new_payment
            .set_visible(!matches!(page, Page::Payment(_)));
        if overview {
            return;
        }
        if matches!(page, Page::Payment(_)) && !self.details.is_collapsed() {
            self.reveal_inspector();
        }
        self.title.set_text(&view.title);
        let details = match page {
            Page::Payment(_) => "Payment Summary",
            Page::Reports => "Preview & Save",
            _ => "Details",
        };
        self.details_toggle.set_label(details);
        if matches!(page, Page::Payment(_) | Page::Reports) {
            self.details_toggle.add_css_class("suggested-action");
        } else {
            self.details_toggle.remove_css_class("suggested-action");
        }
    }

    /// An empty portfolio has no network to pay from.
    pub fn new_payment_available(&self, available: bool) {
        self.new_payment.set_sensitive(available);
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
        .default_width(1360)
        .default_height(870)
        .width_request(640)
        .height_request(480)
        .build();
    let panes = panes(&window);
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
        compact_rows: Cell::new(false),
        navigation: OnceCell::new(),
        status: OnceCell::new(),
        selected_tx: RefCell::new(None),
    });
    let navigation = navigation::Navigation::new(&app);
    app.panes.nav.set_sidebar(Some(&navigation.widget));
    app.panes.header.pack_start(navigation.switcher_button());
    let _ = app.navigation.set(navigation);
    let status = status::StatusBar::new(&app);
    let body = gtk::Box::new(gtk::Orientation::Vertical, 0);
    body.append(&app.panes.header);
    body.append(&app.panes.nav);
    body.append(&status.widget);
    let _ = app.status.set(status);
    app.toasts.set_child(Some(&body));
    app.window.set_content(Some(&app.toasts));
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

/// The overview and the ledger share navigation. Switching between them
/// leaves the reader’s choice to hide the inspector intact.
fn panes(window: &adw::ApplicationWindow) -> Panes {
    let title = label("", &["heading", "page-title"]);
    title.set_ellipsize(gtk::pango::EllipsizeMode::End);
    let header = adw::HeaderBar::new();
    header.set_title_widget(Some(&adw::Bin::new()));
    let nav_toggle = gtk::ToggleButton::builder()
        .icon_name("sidebar-show-symbolic")
        .tooltip_text("Show the Navigation (F9)")
        .build();
    header.pack_start(&nav_toggle);
    header.add_css_class("masthead");
    let brand = hbox(11);
    brand.add_css_class("brand");
    brand.append(&logo(3));
    brand.append(&label("Haskoin Wallet", &["heading"]));
    header.pack_start(&brand);
    let heading = hbox(10);
    heading.add_css_class("record-heading");
    title.set_hexpand(true);
    heading.append(&title);
    let content = adw::Bin::new();
    let page = adw::ToolbarView::new();
    page.add_top_bar(&heading);
    page.set_content(Some(&content));
    page.add_css_class("content-pane");

    let inspector = Inspector::new();
    let details = adw::OverlaySplitView::builder()
        .sidebar_position(gtk::PackType::End)
        .min_sidebar_width(INSPECTOR_WIDTH)
        .max_sidebar_width(INSPECTOR_WIDTH)
        .content(&page)
        .sidebar(&inspector.widget)
        .build();
    let overview = adw::Bin::new();
    let workspace = gtk::Stack::builder()
        .hhomogeneous(false)
        .vhomogeneous(false)
        .build();
    workspace.add_named(&overview, Some("overview"));
    workspace.add_named(&details, Some("record"));
    let nav = adw::OverlaySplitView::builder()
        .min_sidebar_width(232.0)
        .max_sidebar_width(232.0)
        .sidebar_width_fraction(0.19)
        .content(&workspace)
        .vexpand(true)
        .build();
    nav.bind_property("show-sidebar", &nav_toggle, "active")
        .bidirectional()
        .sync_create()
        .build();
    let toggle = nav_toggle.downgrade();
    let update_toggle = move |nav: &adw::OverlaySplitView| {
        if let Some(toggle) = toggle.upgrade() {
            toggle.set_visible(nav.is_collapsed() || !nav.shows_sidebar());
        }
    };
    update_toggle(&nav);
    nav.connect_collapsed_notify(update_toggle.clone());
    nav.connect_show_sidebar_notify(update_toggle);
    let close = inspector.close.clone();
    let weak = details.downgrade();
    close.connect_clicked(move |_| {
        if let Some(details) = weak.upgrade() {
            details.set_show_sidebar(false);
        }
    });
    let (new_payment, details_toggle) = header_buttons(window, &header, &brand, &nav, &details);
    heading.append(&details_toggle);
    Panes {
        header,
        workspace,
        overview,
        nav,
        details,
        title,
        content,
        new_payment,
        details_toggle,
        inspector,
    }
}

/// The actions at the end of the header and their compact captions.
fn header_buttons(
    window: &adw::ApplicationWindow,
    header: &adw::HeaderBar,
    brand: &gtk::Box,
    nav: &adw::OverlaySplitView,
    details: &adw::OverlaySplitView,
) -> (gtk::Button, gtk::Button) {
    let details_toggle = button("Details", &["details-toggle"]);
    details_toggle.set_tooltip_text(Some("Show the Details (Ctrl+I)"));
    details_toggle.set_action_name(Some("win.inspector"));
    let (new_payment, payment_content) =
        header_action("list-add-symbolic", "New Payment", "suggested-action");
    new_payment.set_action_name(Some("win.new-payment"));
    new_payment.set_tooltip_text(Some("Pay from this network (Ctrl+N)"));
    details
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
    let (receive, receive_content) =
        header_action("folder-download-symbolic", "Receive", "receive");
    receive.set_action_name(Some("win.receive"));
    receive.set_tooltip_text(Some("Give out a new address (Ctrl+R)"));
    let (sync, sync_content) = header_action("view-refresh-symbolic", "Sync", "flat");
    sync.set_action_name(Some("win.sync"));
    sync.set_tooltip_text(Some("Sync every portfolio with its server (F5)"));
    for widget in [
        menu.upcast_ref::<gtk::Widget>(),
        new_payment.upcast_ref(),
        receive.upcast_ref(),
        sync.upcast_ref(),
    ] {
        header.pack_end(widget);
    }
    fold_when_narrow(
        window,
        brand,
        nav,
        details,
        &[
            (sync_content, ""),
            (receive_content, ""),
            (payment_content, "Pay"),
        ],
    );
    (new_payment, details_toggle)
}

/// The caption can leave at a breakpoint. Keep the accessible name.
fn header_action(icon: &str, text: &str, class: &str) -> (gtk::Button, adw::ButtonContent) {
    let content = adw::ButtonContent::builder()
        .icon_name(icon)
        .label(text)
        .build();
    let action = button("", &["toolbar-action", class]);
    action.set_child(Some(&content));
    action.update_property(&[gtk::accessible::Property::Label(text)]);
    (action, content)
}

/// The inspector folds below 1280 pixels, and the navigation too below
/// 940. A window applies one breakpoint at a time, the last that fits, so
/// the narrower one folds both panes.
fn fold_when_narrow(
    window: &adw::ApplicationWindow,
    brand: &gtk::Box,
    nav: &adw::OverlaySplitView,
    details: &adw::OverlaySplitView,
    captions: &[(adw::ButtonContent, &str)],
) {
    let fold = |width: &str, panes: &[&adw::OverlaySplitView], compact: bool| {
        let condition = adw::BreakpointCondition::parse(&format!("max-width: {width}"))
            .expect("a valid condition");
        let breakpoint = adw::Breakpoint::new(condition);
        for pane in panes {
            breakpoint.add_setter(*pane, "collapsed", Some(&true.to_value()));
            breakpoint.add_setter(*pane, "show-sidebar", Some(&false.to_value()));
        }
        if compact {
            breakpoint.add_setter(brand, "visible", Some(&false.to_value()));
            for (content, caption) in captions {
                breakpoint.add_setter(content, "label", Some(&caption.to_value()));
            }
        }
        window.add_breakpoint(breakpoint);
    };
    let both = [details, nav];
    fold("1280sp", &[details], false);
    fold("940sp", &both, true);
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
        if app.page() == Page::Summary {
            if let Some(navigation) = app.navigation.get() {
                navigation.open_switcher();
            }
            return;
        }
        let details = &app.panes.details;
        details.set_show_sidebar(!details.shows_sidebar());
    });
    action("navigation", |app| {
        let nav = &app.panes.nav;
        nav.set_show_sidebar(!nav.shows_sidebar());
    });
    action("search", |app| app.focus_search());
    action("switch-portfolio", |app| {
        app.panes.fold_inspector();
        app.panes.fold_navigation();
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
