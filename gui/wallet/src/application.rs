//! The window owns the actions. A worker sends plain Rust data back to GTK.

mod portfolio;
mod receive;

use portfolio::Preference;
use std::{
    cell::{Cell, RefCell},
    rc::Rc,
};

use adw::prelude::*;
use gtk::{
    Orientation::{Horizontal, Vertical},
    gio, glib,
};
use hw_client::Client;

use crate::{
    format::Unit,
    screens::{self, failure, ledger, overview, reports, sync},
    state::{
        Effect, Message, Page, State, Target,
        activity::Link,
        coins::Filter,
        directory::{Directory, Match, Source},
        monthly,
    },
};

enum Register {
    Reports(Rc<reports::Form>),
    Overview(overview::Charts),
    Contacts(ledger::directory::Register<hw_client::ContactEntry>),
    Tags(ledger::directory::Register<hw_client::TagUsage>),
    Transactions(ledger::Register),
    Coins(ledger::coins::Register),
    Addresses(ledger::addresses::Register),
}

impl Register {
    fn editor(&self) -> Option<&Rc<screens::edit::Inline>> {
        match self {
            Self::Contacts(list) => Some(&list.edits),
            Self::Tags(list) => Some(&list.edits),
            Self::Addresses(list) => Some(&list.edits),
            Self::Coins(list) => Some(&list.edits),
            Self::Transactions(list) => Some(&list.edits),
            _ => None,
        }
    }
}

struct App {
    client: Client,
    state: RefCell<State>,
    preference: Preference,
    split: adw::OverlaySplitView,
    page: adw::Bin,
    register: RefCell<Option<Register>>,
    chart_network: Rc<RefCell<String>>,
    attention: Rc<overview::Attention>,
    identity: adw::Bin,
    refresh: gio::SimpleAction,
    edit: gio::SimpleAction,
    sync: gio::SimpleAction,
    spinner: gtk::Spinner,
    busy_delay: RefCell<Option<glib::SourceId>>,
    error: adw::Banner,
    saving: Cell<bool>,
    notice: gtk::Box,
    notice_text: gtk::Label,
    units: adw::ToggleGroup,
    status: Rc<sync::Status>,
}

pub fn open(application: &adw::Application) {
    let window = adw::ApplicationWindow::builder()
        .application(application)
        .title("Haskoin Wallet")
        .default_width(1360)
        .default_height(870)
        .width_request(640)
        .height_request(480)
        .build();
    application.set_accels_for_action("win.refresh", &["F5", "<Control>r"]);
    application.set_accels_for_action("win.navigation", &["F9"]);
    application.set_accels_for_action("win.overview", &["<Alt>Left"]);
    setup(&window, Client::new("hw"), Preference::local());
}

#[cfg(test)]
pub(crate) fn setup_test(
    window: &adw::ApplicationWindow,
    fake: &crate::test_support::support::FakeHw,
) {
    setup(
        window,
        fake.client(),
        Preference::load(fake.directory.join("selection")),
    );
}

fn setup(window: &adw::ApplicationWindow, client: Client, preference: Preference) {
    let page = adw::Bin::new();
    let split = adw::OverlaySplitView::builder()
        .content(&page)
        .min_sidebar_width(0.0)
        .max_sidebar_width(0.0)
        .vexpand(true)
        .build();
    let app = Rc::new(App {
        client,
        state: RefCell::new(State::with_selection(preference.selection())),
        preference,
        page,
        register: RefCell::default(),
        chart_network: Rc::default(),
        attention: overview::Attention::load(glib::user_state_dir().join("haskoin-wallet")),
        split,
        identity: adw::Bin::new(),
        refresh: gio::SimpleAction::new("refresh", None),
        edit: gio::SimpleAction::new("edit", Some(glib::VariantTy::STRING)),
        sync: gio::SimpleAction::new("sync", None),
        spinner: gtk::Spinner::new(),
        busy_delay: RefCell::default(),
        error: adw::Banner::new(""),
        saving: Cell::new(false),
        notice: gtk::Box::new(Horizontal, 8),
        notice_text: screens::wrapped("", "body"),
        units: adw::ToggleGroup::new(),
        status: sync::Status::new(window),
    });
    app.error.set_button_label(Some("Details"));
    app.error.connect_button_clicked(glib::clone!(
        #[weak]
        app,
        move |banner| {
            if let Some(error) = &app.state.borrow().error {
                failure::show_details(banner, error);
            }
        }
    ));
    // Block input during a write without greying out the whole register.
    let keys = gtk::EventControllerKey::new();
    keys.set_propagation_phase(gtk::PropagationPhase::Capture);
    keys.connect_key_pressed(glib::clone!(
        #[weak]
        app,
        #[upgrade_or]
        glib::Propagation::Proceed,
        move |_, _, _, _| app.saving.get().into()
    ));
    app.page.add_controller(keys);
    app.setup_notice();
    window.connect_close_request(glib::clone!(
        #[weak]
        app,
        #[upgrade_or]
        glib::Propagation::Proceed,
        move |_| app.saving.get().into()
    ));
    app.actions(window);
    let root = gtk::Box::new(Vertical, 0);
    root.append(&app.header(window));
    root.append(&app.error);
    root.append(&app.notice);
    root.append(&app.split);
    root.append(&app.footer());
    window.set_content(Some(&root));
    app.page.set_child(Some(&screens::status(
        "Reading portfolio",
        "",
        "folder-open-symbolic",
    )));
    app.dispatch(Message::Refresh);
    window.present();
}

// A tick runs before layout and paint. Queue the work for the main
// loop after that frame, even if the window is not mapped yet.
fn after_paint(widget: &impl IsA<gtk::Widget>, start: impl FnOnce() + 'static) {
    let start = std::cell::Cell::new(Some(start));
    widget.add_tick_callback(move |_, _| {
        if let Some(start) = start.take() {
            glib::idle_add_local_once(start);
        }
        glib::ControlFlow::Break
    });
}

async fn read(
    request: crate::state::Request,
    client: Client,
) -> Result<Box<crate::state::Loaded>, crate::state::Problem> {
    gio::spawn_blocking(move || request.run(&client))
        .await
        .unwrap_or_else(|_| Err("The wallet reader stopped.".into()))
}

fn header_action(action: &str, text: &str, icon: &str) -> (gtk::Button, adw::ButtonContent) {
    let content = adw::ButtonContent::builder()
        .label(text)
        .icon_name(icon)
        .build();
    let button = gtk::Button::builder()
        .action_name(action)
        .css_classes(["secondary"])
        .child(&content)
        .build();
    button.update_property(&[gtk::accessible::Property::Label(text)]);
    (button, content)
}

impl App {
    fn actions(self: &Rc<Self>, window: &adw::ApplicationWindow) {
        let weak = Rc::downgrade(self);
        self.refresh.connect_activate(move |_, _| {
            if let Some(app) = weak.upgrade() {
                app.dispatch(Message::Refresh);
            }
        });
        window.add_action(&self.refresh);
        self.edit.connect_activate(glib::clone!(
            #[weak(rename_to = app)]
            self,
            #[weak]
            window,
            move |_, target| {
                if window.visible_dialog().is_some() || !app.state.borrow().can_edit() {
                    return;
                }
                let Some(action) = target.and_then(|t| t.str()) else {
                    return;
                };
                let Some(form) = app.edit_form(action) else {
                    return;
                };
                let weak = Rc::downgrade(&app);
                form.present(&window, app.client.clone(), move || {
                    if let Some(app) = weak.upgrade() {
                        app.dispatch(Message::Refresh);
                    }
                });
            }
        ));
        window.add_action(&self.edit);
        self.sync.connect_activate(glib::clone!(
            #[weak(rename_to = app)]
            self,
            #[weak]
            window,
            move |_, _| {
                if window.visible_dialog().is_some() || !app.state.borrow_mut().begin_sync() {
                    return;
                }
                app.update_controls();
                glib::spawn_future_local(async move {
                    sync::run(&window, app.client.clone(), app.status.clone()).await;
                    if window.is_visible() {
                        app.dispatch(Message::SyncFinished);
                    }
                });
            }
        ));
        window.add_action(&self.sync);
        window.add_action(&gio::PropertyAction::new(
            "navigation",
            &self.split,
            "show-sidebar",
        ));
        let overview = gio::SimpleAction::new("overview", None);
        let app = self.clone();
        overview.connect_activate(move |_, _| app.dispatch(Message::Overview));
        window.add_action(&overview);
        let select = gio::SimpleAction::new(
            "select-portfolio",
            Some(&<(u32, u64)>::static_variant_type()),
        );
        select.connect_activate(glib::clone!(
            #[weak(rename_to = app)]
            self,
            move |_, target| {
                let Some(key) = target.and_then(|v| v.get::<(u32, u64)>()) else {
                    return;
                };
                let scope = app.state.borrow().snapshot.as_ref().and_then(|snapshot| {
                    snapshot
                        .overview
                        .portfolios
                        .iter()
                        .find(|p| !p.active && (p.fingerprint, p.portfolio) == key)
                        .map(hw_client::PortfolioScope::from)
                });
                if let Some(scope) = scope {
                    app.dispatch(Message::Select(scope));
                }
            }
        ));
        window.add_action(&select);
        let reports = gio::SimpleAction::new("reports", None);
        let app = self.clone();
        reports.connect_activate(move |_, _| app.dispatch(Message::Reports));
        window.add_action(&reports);
        for (name, message) in [
            ("network", Message::Open as fn(String) -> Message),
            ("addresses", Message::Addresses),
            ("pending", Message::Pending),
        ] {
            let action = gio::SimpleAction::new(name, Some(glib::VariantTy::STRING));
            let app = self.clone();
            action.connect_activate(move |_, target| {
                if let Some(value) = target.and_then(|t| t.str()) {
                    app.dispatch(message(value.into()));
                }
            });
            window.add_action(&action);
        }

        for (name, dir) in [("contacts", Directory::Contacts), ("tags", Directory::Tags)] {
            let action = gio::SimpleAction::new(name, None);
            let app = self.clone();
            action.connect_activate(move |_, _| app.dispatch(Message::Directory(dir)));
            window.add_action(&action);
        }
        for name in ["view-contact", "view-address"] {
            let action =
                gio::SimpleAction::new(name, Some(&<(String, String)>::static_variant_type()));
            let app = self.clone();
            action.connect_activate(move |_, target| {
                if let Some((network, address)) = target.and_then(|t| t.get::<(String, String)>()) {
                    let source = if name == "view-contact" {
                        Source::Contact(address)
                    } else {
                        Source::Address(address)
                    };
                    app.dispatch(Message::Source(network, source));
                }
            });
            window.add_action(&action);
        }
        for name in ["contact-activity", "tag-activity"] {
            let action =
                gio::SimpleAction::new(name, Some(&<(String, String)>::static_variant_type()));
            let app = self.clone();
            action.connect_activate(move |_, target| {
                if let Some((network, key)) = target.and_then(|t| t.get::<(String, String)>()) {
                    let filter = if name == "tag-activity" {
                        // An unused tag has no ledger row to supply its colour.
                        let color = app
                            .state
                            .borrow()
                            .tag_directory()
                            .iter()
                            .find(|tag| tag.name == key)
                            .and_then(|tag| tag.color.clone());
                        Match::Tag(key, color)
                    } else {
                        Match::Contact(key)
                    };
                    app.dispatch(Message::Related(network, filter));
                }
            });
            window.add_action(&action);
        }

        let inspect = gio::SimpleAction::new("activity", Some(&Link::static_variant_type()));
        let app = self.clone();
        inspect.connect_activate(move |_, target| {
            if let Some(link) = target.and_then(|t| t.get::<Link>()) {
                app.dispatch(Message::Inspect(link));
            }
        });
        window.add_action(&inspect);

        let coins =
            gio::SimpleAction::new("coins", Some(&<(String, String)>::static_variant_type()));
        let app = self.clone();
        coins.connect_activate(move |_, target| {
            if let Some((network, mode)) = target.and_then(|t| t.get::<(String, String)>())
                && let Some(filter) = Filter::from_name(&mode)
            {
                app.dispatch(Message::Coins(network, filter));
            }
        });
        window.add_action(&coins);
    }

    // Resolve the current filtered row here. A window action can request
    // a form, but it cannot supply the record or authorize a write.
    fn edit_form(&self, action: &str) -> Option<screens::edit::Form> {
        use screens::edit::Form;
        let state = self.state.borrow();
        match self.register.borrow().as_ref()? {
            Register::Contacts(_) if action == "new-contact" => {
                Form::new_contact(&state.snapshot.as_ref()?.overview.networks)
            }
            Register::Contacts(list) if action == "delete-contact" => {
                Some(Form::delete_contact(list.selected()?))
            }
            Register::Tags(list) => Form::tag(action, list.selected(), state.tag_directory()),
            _ => None,
        }
    }

    fn header(&self, window: &adw::ApplicationWindow) -> adw::HeaderBar {
        let bar = adw::HeaderBar::builder()
            .css_classes(["masthead", "flat"])
            .title_widget(&gtk::Box::new(Horizontal, 0))
            .build();
        let toggle = gtk::Button::builder()
            .icon_name("sidebar-show-symbolic")
            .action_name("win.navigation")
            .tooltip_text("Toggle navigation (F9)")
            .build();
        self.split
            .bind_property("sidebar", &toggle, "visible")
            .transform_to(|_, sidebar: Option<gtk::Widget>| Some(sidebar.is_some()))
            .sync_create()
            .build();
        bar.pack_start(&toggle);
        let brand = screens::brand();
        bar.pack_start(&brand);
        bar.pack_start(&self.identity);
        let (refresh, refresh_content) =
            header_action("win.refresh", "Refresh", "view-refresh-symbolic");
        refresh.set_tooltip_text(Some("Read local data again (F5)"));
        // While navigation is absent, give focus back to Refresh after
        // a failed read. GTK otherwise tries to focus the new text with
        // no focus widget when the selectable explanation is mapped.
        self.refresh.connect_enabled_notify(glib::clone!(
            #[weak]
            refresh,
            #[weak(rename_to = split)]
            self.split,
            move |action| {
                if action.is_enabled() && split.sidebar().is_none() {
                    refresh.grab_focus();
                }
            }
        ));
        bar.pack_end(&refresh);
        bar.pack_end(&self.spinner);
        for (size, compact) in [(940, false), (760, true)] {
            let rule = adw::Breakpoint::new(
                adw::BreakpointCondition::parse(&format!("max-width: {size}sp")).unwrap(),
            );
            rule.add_setter(&self.split, "collapsed", Some(&true.to_value()));
            rule.add_setter(&self.split, "show-sidebar", Some(&false.to_value()));
            self.status.compact(&rule);
            rule.add_setter(&brand, "visible", Some(&false.to_value()));
            if compact {
                rule.add_setter(&refresh_content, "label", Some(&"".to_value()));
            }
            window.add_breakpoint(rule);
        }
        bar
    }

    fn footer(self: &Rc<Self>) -> gtk::Box {
        let footer = gtk::Box::new(Horizontal, 10);
        footer.add_css_class("status-strip");
        footer.append(&self.status.widget);
        footer.append(&screens::label("Unit", "caption"));
        for name in ["Coin", "bit", "sat"] {
            self.units.add(adw::Toggle::builder().label(name).build());
        }
        let app = Rc::downgrade(self);
        self.units.connect_active_notify(move |units| {
            if let Some(app) = app.upgrade()
                && let Some(&unit) = [Unit::Coin, Unit::Bit, Unit::Sat].get(units.active() as usize)
            {
                app.dispatch(Message::Unit(unit));
            }
        });
        footer.append(&self.units);
        footer
    }

    // Keep edit warnings across a refresh without pushing the controls
    // out of a short window when hw reports several affected payments.
    fn setup_notice(&self) {
        self.notice.set_visible(false);
        self.notice.add_css_class("edit-notice");
        self.notice_text.set_selectable(true);
        let scroll = gtk::ScrolledWindow::builder()
            .hexpand(true)
            .hscrollbar_policy(gtk::PolicyType::Never)
            .propagate_natural_height(true)
            .max_content_height(60)
            .child(&self.notice_text)
            .build();
        let dismiss = gtk::Button::builder()
            .icon_name("window-close-symbolic")
            .tooltip_text("Dismiss")
            .css_classes(["flat"])
            .valign(gtk::Align::Center)
            .build();
        dismiss.connect_clicked(glib::clone!(
            #[weak(rename_to = notice)]
            self.notice,
            move |_| notice.set_visible(false)
        ));
        self.notice.append(&scroll);
        self.notice.append(&dismiss);
    }

    fn show_notice(&self, text: &str) {
        self.notice_text.set_text(text);
        self.notice.set_visible(true);
    }

    fn save(self: &Rc<Self>, scope: Option<hw_client::PortfolioScope>, edit: hw_client::Edit) {
        if self.saving.get() || !self.state.borrow().can_edit() {
            return;
        }
        self.saving.set(true);
        self.notice.set_visible(false);
        self.update_controls();
        let app = self.clone();
        glib::spawn_future_local(async move {
            let result = screens::edit::write(app.client.clone(), scope, edit).await;
            if let Some((title, message)) = result.notice {
                app.show_notice(&format!("{title}. {message}"));
            }
            if let Some(hw_client::Edit::RenameTag { tag, name }) = result.saved
                && let Some(Register::Tags(list)) = app.register.borrow_mut().as_mut()
            {
                list.follow_rename(&tag, name);
            }
            app.saving.set(false);
            app.dispatch(Message::Refresh);
        });
    }

    fn dispatch(self: &Rc<Self>, message: Message) {
        if self.saving.get() {
            return;
        }
        if matches!(
            message,
            Message::Select(_)
                | Message::Open(_)
                | Message::Inspect(_)
                | Message::Directory(_)
                | Message::Source(..)
                | Message::Related(..)
                | Message::Reports
                | Message::Overview
                | Message::Coins(..)
                | Message::Addresses(_)
        ) && self.split.is_collapsed()
        {
            self.split.set_show_sidebar(false);
        }
        let keep_navigation = matches!(&message, Message::Loaded(_, Ok(data))
            if data.keeps_navigation(&self.state.borrow()));
        let effect = self.state.borrow_mut().update(message);
        match effect {
            Effect::None => (),
            Effect::Render(request) => {
                self.render(keep_navigation);
                if let Some(request) = request {
                    self.load_monthly(request);
                }
            }
            Effect::InspectSource(position) => {
                // A link starts with unfiltered rows. Only this first render
                // follows it, so a refresh preserves a later selection.
                self.register.take();
                self.render(keep_navigation);
                match self.register.borrow().as_ref() {
                    Some(Register::Contacts(list)) => list.inspect(position),
                    Some(Register::Addresses(list)) => list.inspect(position),
                    _ => unreachable!("a tag source opens a contact or address"),
                }
            }
            Effect::Load(request) => {
                let id = request.id();
                let weak = Rc::downgrade(self);
                let client = self.client.clone();
                glib::spawn_future_local(async move {
                    let result = read(request, client).await;
                    if let Some(app) = weak.upgrade() {
                        app.dispatch(Message::Loaded(id, result));
                    }
                });
            }
        }
        self.update_controls();
    }

    fn update_controls(self: &Rc<Self>) {
        let state = self.state.borrow();
        let saving = self.saving.get();
        let busy = state.reading() || saving;
        let editable = state.can_edit() && !saving;
        self.refresh.set_enabled(!busy);
        if let Some(Register::Addresses(list)) = self.register.borrow().as_ref() {
            list.set_creation_enabled(!saving && state.can_receive());
        }
        self.edit.set_enabled(editable);
        if let Some(editor) = self.register.borrow().as_ref().and_then(Register::editor) {
            editor.set_enabled(editable);
        }
        self.page.set_can_target(!saving);
        self.identity.set_sensitive(!busy);
        self.sync.set_enabled(!saving && state.can_sync());
        self.show_busy(busy);
        self.units.set_sensitive(!busy && state.snapshot.is_some());
        if let Some(sidebar) = self.split.sidebar() {
            sidebar.set_can_target(!busy);
        }
        if let Some(error) = &state.error {
            let title = failure::title(error, "Could not read the wallet");
            self.error
                .set_title(&format!("{title}. Showing the previous data."));
        }
        self.error
            .set_revealed(state.error.is_some() && state.snapshot.is_some());
    }

    // A local write and its refresh often finish within a few frames.
    // Disable actions immediately, but only show progress for a longer wait.
    fn show_busy(self: &Rc<Self>, busy: bool) {
        if !busy {
            if let Some(delay) = self.busy_delay.take() {
                delay.remove();
            }
            self.spinner.set_spinning(false);
        } else if !self.spinner.is_spinning() && self.busy_delay.borrow().is_none() {
            let app = Rc::downgrade(self);
            let delay =
                glib::timeout_add_local_once(std::time::Duration::from_millis(150), move || {
                    if let Some(app) = app.upgrade() {
                        app.busy_delay.take();
                        app.spinner.set_spinning(true);
                    }
                });
            self.busy_delay.replace(Some(delay));
        }
    }

    fn load_monthly(self: &Rc<Self>, request: monthly::Request) {
        let cache = Rc::downgrade(&self.state.borrow().monthly);
        let weak = Rc::downgrade(self);
        let client = self.client.clone();
        after_paint(&self.page, move || {
            glib::spawn_future_local(async move {
                if cache.strong_count() == 0 {
                    return;
                }
                let result = gio::spawn_blocking(move || request.run(&client))
                    .await
                    .unwrap_or_else(|_| Err("The wallet reader stopped.".into()));
                let (Some(app), Some(cache)) = (weak.upgrade(), cache.upgrade()) else {
                    return;
                };
                let missing = result
                    .as_ref()
                    .is_err_and(|e| e.reason() == Some(hw_client::Reason::UnknownPortfolio));
                if let Some(Register::Overview(charts)) = app.register.borrow().as_ref() {
                    charts.show(cache.get_or_init(|| result.map_err(|e| e.detail())));
                }
                if missing {
                    app.dispatch(Message::MonthlyPortfolioMissing);
                }
            });
        });
    }

    fn render(self: &Rc<Self>, keep_navigation: bool) {
        let state = self.state.borrow();
        let Some(snapshot) = &state.snapshot else {
            if let Some(error) = &state.error {
                self.page
                    .set_child(Some(&failure::page(error, "Could not read the wallet")));
            }
            return;
        };
        if self.split.sidebar().is_none() {
            self.split.set_max_sidebar_width(232.0);
            self.split.set_min_sidebar_width(232.0);
        }
        let unit = state.display_unit();
        if let Some(key) = state.selection()
            && state.active().is_some()
            && self.preference.selection() != Some(key)
        {
            self.chart_network.borrow_mut().clear();
            self.register.take();
            self.preference.remember(key);
        }
        if !keep_navigation {
            self.identity
                .set_child(overview::chooser(&snapshot.overview.portfolios).as_ref());
            self.split.set_sidebar(Some(&overview::navigation(&state)));
            let caption = state
                .active()
                .map(|p| format!("Local wallet data  ·  wallet{}  ·  {}", p.wallet, p.name))
                .unwrap_or_else(|| "Local wallet data".to_owned());
            self.status.set_wallet(&caption);
        }
        let previous = self.register.take();
        let page = match &snapshot.page {
            Page::Transactions(network, rows, target, locks) => {
                let previous = match previous {
                    Some(Register::Transactions(old)) => Some(old),
                    _ => None,
                };
                let open = previous.is_none();
                let initial = match target {
                    Some(Target::Filter(filter)) if open => Some(filter),
                    _ => None,
                };
                let (widget, register) = ledger::view_filtered(
                    network,
                    unit,
                    rows.clone(),
                    previous,
                    initial,
                    locks.clone(),
                );
                if open && let Some(Target::Inspect(selection)) = target {
                    register.follow(selection);
                }
                self.register
                    .replace(Some(Register::Transactions(register)));
                widget
            }
            Page::Reports(rows) => {
                let previous = match previous {
                    Some(Register::Reports(old)) => Some(old),
                    _ => None,
                };
                let (widget, form) = reports::view(state.active(), rows, previous);
                self.register.replace(Some(Register::Reports(form)));
                widget
            }
            Page::Contacts(rows) => {
                let previous = match previous {
                    Some(Register::Contacts(old)) => Some(old),
                    _ => None,
                };
                let (widget, register) =
                    ledger::directory::view(rows.clone(), state.active(), previous);
                self.register.replace(Some(Register::Contacts(register)));
                widget
            }
            Page::Tags(rows) => {
                let previous = match previous {
                    Some(Register::Tags(old)) => Some(old),
                    _ => None,
                };
                let (widget, register) =
                    ledger::directory::view(rows.clone(), state.active(), previous);
                self.register.replace(Some(Register::Tags(register)));
                widget
            }
            Page::Coins(network, rows, filter, locks) => {
                let previous = match previous {
                    Some(Register::Coins(old)) => Some(old),
                    _ => None,
                };
                let (widget, register) = ledger::coins::view(
                    network,
                    unit,
                    rows.clone(),
                    *filter,
                    locks.clone(),
                    previous,
                );
                self.register.replace(Some(Register::Coins(register)));
                widget
            }
            Page::Addresses(network, rows, locks) => {
                let previous = match previous {
                    Some(Register::Addresses(old)) => Some(old),
                    _ => None,
                };
                let (widget, register) =
                    ledger::addresses::view(network, unit, rows.clone(), locks.clone(), previous);
                if let Some(portfolio) = state.active() {
                    self.connect_receive(&register, portfolio.into(), network);
                }
                self.register.replace(Some(Register::Addresses(register)));
                widget
            }
            Page::Overview(balances, activity) => {
                let networks = state.active().map_or(&[][..], |p| &p.networks[..]);
                let charts = overview::Charts::new(unit, self.chart_network.clone(), networks);
                let page = overview::view(
                    &snapshot.overview,
                    balances,
                    activity.as_ref(),
                    &charts,
                    &self.attention,
                );
                if let Some(result) = state.monthly.get() {
                    charts.show(result);
                }
                self.register.replace(Some(Register::Overview(charts)));
                page
            }
        };
        if let Some(register) = self.register.borrow().as_ref()
            && let Some(editor) = register.editor()
        {
            let scope = match register {
                Register::Contacts(_) | Register::Tags(_) => None,
                _ => state.active().map(Into::into),
            };
            let weak = Rc::downgrade(self);
            editor.connect(self.client.clone(), move |edit| {
                if let Some(app) = weak.upgrade() {
                    app.save(scope, edit);
                }
            });
        }
        self.page.set_child(Some(&page));
        drop(state);
        self.units.set_active(unit as u32);
    }
}

#[cfg(test)]
mod sync_tests;

#[cfg(test)]
mod tests {
    use super::*;
    use std::{cell::Cell, time::Duration};

    // A contact source must reveal the contact details without a second click.
    #[gtk::test]
    #[ignore = "requires an isolated display"]
    async fn a_tag_source_opens_the_contact_inspector() {
        let wallet = crate::test_support::edit::Wallet::open("win.coins").await;
        WidgetExt::activate_action(
            &wallet.window,
            "win.view-contact",
            Some(&("btc", "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU").to_variant()),
        )
        .unwrap();
        wallet.ready().await;
        wallet.visible_inspector().await;
        assert_eq!(wallet.detail_name().await, "Landlord");
    }

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    async fn the_overview_paints_before_the_deferred_read_starts() {
        crate::test_support::init();
        let page = adw::Bin::new();
        let window = adw::Window::builder().content(&page).build();
        let painted = Rc::new(Cell::new(false));
        let started = Rc::new(Cell::new(None));
        let result = started.clone();
        let flag = painted.clone();
        after_paint(&page, move || result.set(Some(flag.get())));
        window.present();
        window
            .frame_clock()
            .unwrap()
            .connect_after_paint(move |_| painted.set(true));
        for _ in 0..100 {
            if started.get().is_some() {
                break;
            }
            glib::timeout_future(Duration::from_millis(10)).await;
        }
        window.close();
        assert_eq!(started.get(), Some(true));
    }
}
