//! Progress temporarily takes the wallet label's place. A saved result
//! stays beside Details independently of the current wallet and portfolio.
//! Only an explicit request for details or a scan question opens a dialog.

use super::{Report, progress::step_text};
use crate::screens::flexible;
use adw::prelude::*;
use gtk::glib;
use hw_client::Progress;
use std::{
    cell::{Cell, RefCell},
    rc::Rc,
    time::{Duration, SystemTime},
};

fn elapsed_caption(minutes: u64) -> String {
    let (count, unit) = match minutes {
        0 => return "Synced just now".into(),
        1..60 => (minutes, "minute"),
        60..1440 => (minutes / 60, "hour"),
        _ => (minutes / 1440, "day"),
    };
    let plural = if count == 1 { "" } else { "s" };
    format!("Synced {count} {unit}{plural} ago")
}

// The footer uses the largest whole unit and changes to plural after one.
#[test]
fn the_sync_age_uses_whole_minutes_hours_and_days() {
    for (minutes, expected) in [
        (0, "Synced just now"),
        (1, "Synced 1 minute ago"),
        (2, "Synced 2 minutes ago"),
        (59, "Synced 59 minutes ago"),
        (60, "Synced 1 hour ago"),
        (119, "Synced 1 hour ago"),
        (120, "Synced 2 hours ago"),
        (1439, "Synced 23 hours ago"),
        (1440, "Synced 1 day ago"),
        (2880, "Synced 2 days ago"),
    ] {
        assert_eq!(elapsed_caption(minutes), expected);
    }
}

pub struct Status {
    pub widget: gtk::Box,
    captions: gtk::Box,
    wallet: gtk::Label,
    line: gtk::Box,
    mark: gtk::Box,
    bar: gtk::ProgressBar,
    text: gtk::Label,
    scope: gtk::Label,
    control: gtk::Stack,
    pub(super) stop: gtk::Button,
    details: gtk::Button,
    dialog: RefCell<Option<adw::Dialog>>,
    clock: Cell<Option<glib::SourceId>>,
}

impl Status {
    pub fn new(window: &adw::ApplicationWindow) -> Rc<Self> {
        let widget = gtk::Box::new(gtk::Orientation::Horizontal, 10);
        widget.set_hexpand(true);
        let mark = gtk::Box::new(gtk::Orientation::Horizontal, 0);
        mark.set_valign(gtk::Align::Center);
        mark.add_css_class("sync-mark");
        let bar = gtk::ProgressBar::builder()
            .width_request(120)
            .valign(gtk::Align::Center)
            .visible(false)
            .build();
        let wallet = flexible("Local wallet data", "caption");
        // Reserve room for the default wallet and portfolio names beside a warning.
        wallet.set_width_chars(34);
        let text = flexible("", "caption");
        text.set_hexpand(false);
        let scope = flexible("", "caption");
        scope.set_hexpand(false);
        let line = gtk::Box::new(gtk::Orientation::Horizontal, 8);
        line.set_visible(false);
        line.set_halign(gtk::Align::Start);
        line.append(&text);
        line.append(&scope);
        let captions = gtk::Box::new(gtk::Orientation::Horizontal, 10);
        captions.set_hexpand(true);
        captions.set_valign(gtk::Align::Center);
        captions.append(&wallet);
        captions.append(&line);
        widget.append(&mark);
        widget.append(&bar);
        widget.append(&captions);
        let details = gtk::Button::builder()
            .label("Details")
            .tooltip_text("Show sync details")
            .css_classes(["flat", "caption"])
            .visible(false)
            .build();
        widget.append(&details);

        // Reserve the same space for both actions, even when their labels differ.
        let control = gtk::Stack::new();
        control.set_valign(gtk::Align::Center);
        let sync = gtk::Button::builder()
            .label("Sync")
            .action_name("win.sync")
            .css_classes(["sync"])
            .tooltip_text("Sync all portfolios with their servers. A pending payment you sent may be sent again if the server no longer lists it.")
            .build();
        let stop = gtk::Button::builder()
            .label("Stop")
            .tooltip_text("Stop sync")
            .build();
        control.add_named(&sync, Some("sync"));
        control.add_named(&stop, Some("stop"));
        widget.append(&control);
        let status = Rc::new(Self {
            widget,
            captions,
            wallet,
            line,
            mark,
            bar,
            text,
            scope,
            control,
            stop,
            details,
            dialog: RefCell::default(),
            clock: Cell::default(),
        });
        status.details.connect_clicked(glib::clone!(
            #[weak]
            status,
            #[weak]
            window,
            move |_| {
                if let Some(dialog) = status.dialog.borrow().as_ref() {
                    dialog.present(Some(&window));
                }
            }
        ));
        status
    }

    pub fn compact(&self, rule: &adw::Breakpoint) {
        rule.add_setter(&self.widget, "spacing", Some(&6.to_value()));
        rule.add_setter(&self.scope, "visible", Some(&false.to_value()));
        rule.add_setter(&self.bar, "width-request", Some(&60.to_value()));
        // Stack the wallet and result within the height of the unit selector.
        rule.add_setter(
            &self.captions,
            "orientation",
            Some(&gtk::Orientation::Vertical.to_value()),
        );
        rule.add_setter(&self.captions, "spacing", Some(&0.to_value()));
    }

    pub fn set_wallet(&self, caption: &str) {
        self.wallet.set_text(caption);
        self.wallet.set_tooltip_text(Some(caption));
    }

    fn caption(&self, text: &str, attention: bool) {
        self.text.set_text(text);
        self.text.set_tooltip_text(Some(text));
        self.mark
            .set_css_classes(&["sync-mark", if attention { "attention" } else { "active" }]);
    }

    fn message(&self, text: &str, attention: bool) {
        self.scope.set_text("");
        self.bar.set_visible(false);
        self.caption(text, attention);
    }

    pub(super) fn start(&self, dialog: &adw::Dialog) {
        if let Some(clock) = self.clock.take() {
            clock.remove();
        }
        self.wallet.set_visible(false);
        self.line.set_visible(true);
        self.dialog.replace(Some(dialog.clone()));
        self.message("Starting sync…", false);
        self.details.set_visible(true);
        self.stop.set_sensitive(true);
        self.control.set_visible_child(&self.stop);
    }

    pub(super) fn step(&self, progress: &Progress) {
        let (name, count, fraction) = step_text(&progress.step);
        let mut text = name.to_owned();
        if !count.is_empty() {
            text.push_str(&format!(" · {count}"));
        }
        let mut scope = format!("·  {}", progress.network);
        if let Some(pool) = &progress.scope {
            scope.push_str(&format!(
                "  ·  wallet{}  ·  portfolio{}",
                pool.wallet, pool.portfolio
            ));
        }
        self.caption(&text, false);
        self.scope.set_text(&scope);
        self.text
            .set_tooltip_text(Some(&format!("{text}  {scope}")));
        if let Some(fraction) = fraction {
            self.bar.set_fraction(fraction);
        }
        self.bar.set_visible(fraction.is_some());
    }

    pub(super) fn resume(&self) {
        self.message("Sync in progress", false);
    }

    pub(super) fn waiting(&self) {
        self.message("Sync paused · Waiting for your answer", true);
    }

    pub(super) fn stopping(&self) {
        self.message("Stopping sync…", false);
        self.stop.set_sensitive(false);
    }

    pub(super) fn finish(
        self: &Rc<Self>,
        dialog: adw::Dialog,
        report: Report,
        warning: Option<&'static str>,
    ) {
        self.wallet.set_visible(true);
        self.control.set_visible_child_name("sync");
        let title = dialog.title();
        self.dialog.replace(Some(dialog));
        if !matches!(report, Report::Complete) {
            self.result_message(&title, matches!(report, Report::Attention), warning);
            return;
        }

        // Time the whole GUI run. A portfolio timestamp belongs to just one network.
        let finished = SystemTime::now();
        self.result_message(&elapsed_caption(0), false, warning);
        let weak = Rc::downgrade(self);
        let clock = glib::timeout_add_local(Duration::from_secs(60), move || {
            let Some(status) = weak.upgrade() else {
                return glib::ControlFlow::Break;
            };
            let text = match finished.elapsed() {
                Ok(age) => elapsed_caption(age.as_secs() / 60),
                Err(_) => title.to_string(),
            };
            status.result_message(&text, false, warning);
            glib::ControlFlow::Continue
        });
        self.clock.set(Some(clock));
    }

    fn result_message(&self, text: &str, attention: bool, warning: Option<&str>) {
        if let Some(why) = warning {
            self.message(&format!("{text}  ·  {why}"), true);
        } else {
            self.message(text, attention);
        }
    }
}
