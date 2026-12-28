//! Progress temporarily takes the wallet label's place. A saved result
//! stays beside Details independently of the current wallet and portfolio.
//! Only an explicit request for details or a scan question opens a dialog.

use super::progress::step_text;
use crate::screens::flexible;
use adw::prelude::*;
use gtk::glib;
use hw_client::Progress;
use std::{cell::RefCell, rc::Rc};

pub struct Status {
    pub widget: gtk::Box,
    wallet: gtk::Label,
    line: gtk::Box,
    mark: gtk::Box,
    bar: gtk::ProgressBar,
    text: gtk::Label,
    scope: gtk::Label,
    pub(super) stop: gtk::Button,
    details: gtk::Button,
    dialog: RefCell<Option<adw::Dialog>>,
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
        wallet.set_hexpand(false);
        // Reserve room for the default wallet and portfolio names beside a warning.
        wallet.set_width_chars(34);
        let text = flexible("", "caption");
        text.set_hexpand(false);
        let scope = flexible("", "caption");
        scope.set_hexpand(false);
        let line = gtk::Box::new(gtk::Orientation::Horizontal, 8);
        line.set_hexpand(true);
        line.set_halign(gtk::Align::Start);
        line.append(&text);
        line.append(&scope);
        widget.append(&mark);
        widget.append(&wallet);
        widget.append(&bar);
        widget.append(&line);
        let button = |name: &str, tooltip: &str| {
            let button = gtk::Button::builder()
                .label(name)
                .tooltip_text(tooltip)
                .css_classes(["flat", "caption"])
                .visible(false)
                .build();
            widget.append(&button);
            button
        };
        let details = button("Details", "Show sync details");
        let stop = button("Stop", "Stop sync");
        let status = Rc::new(Self {
            widget,
            wallet,
            line,
            mark,
            bar,
            text,
            scope,
            stop,
            details,
            dialog: RefCell::default(),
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
        self.wallet.set_visible(false);
        self.line.set_halign(gtk::Align::Start);
        self.dialog.replace(Some(dialog.clone()));
        self.message("Starting sync…", false);
        self.details.set_visible(true);
        self.stop.set_sensitive(true);
        self.stop.set_visible(true);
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

    pub(super) fn finish(&self, dialog: adw::Dialog, attention: bool, warning: Option<&str>) {
        self.wallet.set_visible(true);
        self.line.set_halign(gtk::Align::End);
        self.stop.set_visible(false);
        let mut text = dialog.title().to_string();
        if let Some(why) = warning {
            text.push_str(&format!("  ·  {why}"));
        }
        self.message(&text, attention || warning.is_some());
        self.dialog.replace(Some(dialog));
    }
}
