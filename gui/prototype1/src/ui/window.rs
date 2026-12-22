//! The window: a sidebar and a content pane that fold into one on a narrow
//! window, the toasts over them, and the actions of the primary menu.

use std::cell::{Cell, RefCell};
use std::collections::HashMap;
use std::rc::Rc;

use adw::prelude::*;
use gtk::{gio, glib};

use super::{App, Page, about, preferences, sidebar};
use crate::mock;
use crate::model::{Active, Unit};

pub fn build(application: &adw::Application) -> Rc<App> {
    let window = adw::ApplicationWindow::builder()
        .application(application)
        .title("Haskoin Wallet")
        .default_width(1200)
        .default_height(780)
        .width_request(360)
        .height_request(480)
        .build();
    let split = adw::NavigationSplitView::builder()
        .min_sidebar_width(250.0)
        .max_sidebar_width(300.0)
        .build();
    let content = adw::NavigationView::new();
    split.set_content(Some(&adw::NavigationPage::new(&content, "Haskoin Wallet")));
    let toasts = adw::ToastOverlay::new();
    toasts.set_child(Some(&split));
    window.set_content(Some(&toasts));
    fold_when_narrow(&window, &split);

    let app = Rc::new(App {
        window,
        split,
        content,
        toasts,
        data: RefCell::new(mock::data()),
        active: Cell::new(Active {
            wallet: 0,
            portfolio: 0,
        }),
        unit: Cell::new(Unit::Coin),
        current: Cell::new(Page::Overview),
        pages: RefCell::new(HashMap::new()),
        stale: Cell::new(false),
        send: RefCell::new(None),
        sidebar: RefCell::new(None),
        unit_watchers: RefCell::new(Vec::new()),
    });
    let side = sidebar::Sidebar::new(&app, primary_menu());
    app.split.set_sidebar(Some(&adw::NavigationPage::new(
        &side.widget,
        "Haskoin Wallet",
    )));
    *app.sidebar.borrow_mut() = Some(side);
    let weak = Rc::downgrade(&app);
    app.content.connect_popped(move |_, _| {
        if let Some(app) = weak.upgrade() {
            app.rebuild_if_stale();
        }
    });
    add_actions(&app);
    app.show(Page::Overview);
    // The signals of the screens hold the app weakly: the window holds it
    // for as long as the window lives
    let keep = app.clone();
    app.window.connect_destroy(move |_| {
        let _ = &keep;
    });
    app
}

/// One pane on a window too narrow for two
fn fold_when_narrow(window: &adw::ApplicationWindow, split: &adw::NavigationSplitView) {
    let condition = adw::BreakpointCondition::parse("max-width: 720sp").expect("a valid condition");
    let breakpoint = adw::Breakpoint::new(condition);
    breakpoint.add_setter(split, "collapsed", Some(&true.to_value()));
    window.add_breakpoint(breakpoint);
}

fn primary_menu() -> gio::Menu {
    let appearance = gio::Menu::new();
    appearance.append(Some("Follow the System"), Some("win.style::system"));
    appearance.append(Some("Light"), Some("win.style::light"));
    appearance.append(Some("Dark"), Some("win.style::dark"));
    let menu = gio::Menu::new();
    menu.append(Some("Preferences"), Some("win.preferences"));
    menu.append_section(Some("Appearance"), &appearance);
    let about = gio::Menu::new();
    about.append(Some("About Haskoin Wallet"), Some("win.about"));
    menu.append_section(None, &about);
    menu
}

fn add_actions(app: &Rc<App>) {
    let window = &app.window;
    let action = |name: &str, run: fn(&Rc<App>)| {
        let action = gio::SimpleAction::new(name, None);
        let weak = Rc::downgrade(app);
        action.connect_activate(move |_, _| {
            if let Some(app) = weak.upgrade() {
                run(&app);
            }
        });
        window.add_action(&action);
    };
    action("preferences", preferences::present);
    action("about", about::present);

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
    window.add_action(&style);

    if let Some(application) = window.application() {
        application.set_accels_for_action("win.preferences", &["<Control>comma"]);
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
