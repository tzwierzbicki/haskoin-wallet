//! The status bar across the bottom of the window: the state of the sync
//! at the left, or its progress while it runs, and the unit of every
//! amount at the right.

use std::cell::Cell;
use std::rc::{Rc, Weak};

use adw::prelude::*;

use super::widgets::{hbox, label, spacer};
use super::{App, Page};
use crate::format;
use crate::model::{Network, Unit};

/// The bar across the bottom of the window: the sync at the left, the
/// unit at the right
pub struct StatusBar {
    pub widget: gtk::Box,
    dot: gtk::Box,
    text: gtk::Label,
    progress: gtk::ProgressBar,
    units: adw::ToggleGroup,
    coin: adw::Toggle,
    pub running: Cell<bool>,
    app: Weak<App>,
}

/// The name of each unit in the toggle group
fn unit_key(unit: Unit) -> &'static str {
    match unit {
        Unit::Coin => "coin",
        Unit::Bit => "bit",
        Unit::Sat => "sat",
    }
}

impl StatusBar {
    /// The bar, synced, in the unit of the app
    pub fn new(app: &Rc<App>) -> Rc<StatusBar> {
        let dot = hbox(0);
        dot.set_valign(gtk::Align::Center);
        let text = label("", &["status-text"]);
        text.set_ellipsize(gtk::pango::EllipsizeMode::End);
        let progress = gtk::ProgressBar::new();
        progress.set_valign(gtk::Align::Center);
        progress.set_visible(false);
        let units = adw::ToggleGroup::new();
        units.add_css_class("units");
        let coin = adw::Toggle::builder().name("coin").label("btc").build();
        units.add(coin.clone());
        for unit in [Unit::Bit, Unit::Sat] {
            let key = unit_key(unit);
            units.add(adw::Toggle::builder().name(key).label(key).build());
        }
        units.set_tooltip_text(Some("The unit of every amount"));
        units.set_active_name(Some(unit_key(app.unit())));
        let weak = Rc::downgrade(app);
        units.connect_active_name_notify(move |units| {
            let unit = Unit::ALL
                .into_iter()
                .find(|&u| units.active_name().as_deref() == Some(unit_key(u)));
            if let (Some(app), Some(unit)) = (weak.upgrade(), unit) {
                app.set_unit(unit);
            }
        });
        let widget = hbox(10);
        widget.add_css_class("statusbar");
        widget.append(&dot);
        widget.append(&progress);
        widget.append(&text);
        widget.append(&spacer());
        widget.append(&label("Unit", &["dim-label"]));
        widget.append(&units);
        let bar = Rc::new(StatusBar {
            widget,
            dot,
            text,
            progress,
            units,
            coin,
            running: Cell::new(false),
            app: Rc::downgrade(app),
        });
        bar.refresh();
        bar
    }

    /// When the active portfolio last synced, and the tips of the chains.
    /// A sync more than a day old turns the dot from green to amber.
    pub fn refresh(&self) {
        let Some(app) = self.app.upgrade() else {
            return;
        };
        let coin = match app.page() {
            Page::Network(Network::Bch) | Page::Payment(Network::Bch) => "bch",
            _ => "btc",
        };
        self.coin.set_label(Some(coin));
        if self.running.get() {
            return;
        }
        let data = app.data();
        let synced = app.portfolio().synced;
        let mut text = format!("Synced {}", format::ago(synced, data.now));
        for (network, tip) in &data.tips {
            text.push_str(&format!(" · {} block {tip}", network.name()));
        }
        self.text.set_text(&text);
        let old = data.now.0 - synced.0 > 86_400;
        self.dot
            .set_css_classes(&["mark", if old { "sync-old" } else { "sync-ok" }]);
        self.progress.set_visible(false);
    }

    /// Show a unit chosen elsewhere, as in the preferences
    pub fn show_unit(&self, unit: Unit) {
        self.units.set_active_name(Some(unit_key(unit)));
    }

    /// A step of a running sync, with a bar when it knows its total
    pub fn show_step(&self, text: &str, fraction: Option<f64>) {
        self.dot.set_css_classes(&["mark", "sync-busy"]);
        self.text.set_text(text);
        self.progress.set_visible(fraction.is_some());
        self.progress.set_fraction(fraction.unwrap_or(0.0));
    }
}
