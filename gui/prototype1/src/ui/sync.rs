//! The sync at the bottom of the sidebar: when the wallet last synced, and
//! a sync on a click. The prototype plays the steps a sync of hw goes
//! through, one at a time, with a bar when the step knows its total, then
//! the question hw asks when a store reports too many used addresses.

use std::cell::Cell;
use std::rc::{Rc, Weak};
use std::time::Duration;

use adw::prelude::*;
use gtk::glib;

use super::App;
use super::widgets::{hbox, label, vbox};
use crate::format;

pub struct SyncBar {
    pub widget: gtk::Button,
    dot: gtk::Box,
    status: gtk::Label,
    step: gtk::Label,
    bar: gtk::ProgressBar,
    details: gtk::Revealer,
    running: Cell<bool>,
    app: Weak<App>,
}

/// A step of a sync, as the status line of hw tells it
enum Step {
    Plain(String),
    /// A task that counts its work: its name, its total, what it counts
    Counted(String, u32, &'static str),
    /// The scan past the last used address, counting what it finds
    Scan(u32),
}

impl SyncBar {
    pub fn new(app: &Rc<App>) -> Rc<SyncBar> {
        let dot = gtk::Box::new(gtk::Orientation::Horizontal, 0);
        dot.add_css_class("sync-dot");
        dot.set_valign(gtk::Align::Center);
        let status = label("", &["sync-status"]);
        let top = hbox(10);
        top.append(&dot);
        top.append(&status);
        let step = label("", &["caption", "dim-label"]);
        step.set_wrap(true);
        let bar = gtk::ProgressBar::new();
        bar.add_css_class("osd");
        let inner = vbox(6);
        inner.append(&step);
        inner.append(&bar);
        inner.set_margin_top(8);
        let details = gtk::Revealer::builder()
            .child(&inner)
            .transition_type(gtk::RevealerTransitionType::SlideUp)
            .build();
        let content = vbox(0);
        content.append(&top);
        content.append(&details);
        let widget = gtk::Button::builder()
            .child(&content)
            .tooltip_text("Sync every portfolio with its server")
            .build();
        widget.add_css_class("flat");
        widget.add_css_class("sync-button");
        let bar = Rc::new(SyncBar {
            widget,
            dot,
            status,
            step,
            bar,
            details,
            running: Cell::new(false),
            app: Rc::downgrade(app),
        });
        let weak = Rc::downgrade(&bar);
        bar.widget.connect_clicked(move |_| {
            if let Some(bar) = weak.upgrade() {
                bar.start();
            }
        });
        bar
    }

    /// Show when the active portfolio last synced. A sync more than a day
    /// old turns the dot from green to amber.
    pub fn refresh(&self) {
        let Some(app) = self.app.upgrade() else {
            return;
        };
        let (synced, now) = (app.portfolio().synced, app.data().now);
        self.status
            .set_text(&format!("Synced {}", format::ago(synced, now)));
        let old = now.0 - synced.0 > 86_400;
        self.dot
            .set_css_classes(&["sync-dot", if old { "old" } else { "ok" }]);
    }

    pub fn start(self: &Rc<Self>) {
        if self.running.replace(true) {
            return;
        }
        self.dot.set_css_classes(&["sync-dot", "busy"]);
        self.status.set_text("Syncing…");
        self.details.set_reveal_child(true);
        let bar = self.clone();
        glib::spawn_future_local(async move {
            for step in steps() {
                bar.play(step).await;
            }
            bar.ask_to_keep_looking();
        });
    }

    async fn play(&self, step: Step) {
        let pause = |ms| glib::timeout_future(Duration::from_millis(ms));
        match step {
            Step::Plain(text) => {
                self.show(&text, None);
                pause(700).await;
            }
            Step::Counted(text, total, what) => {
                for done in (0..=total)
                    .step_by((total as usize / 12).max(1))
                    .chain([total])
                {
                    self.show(
                        &format!("{text}  {done}/{total}{what}"),
                        Some(f64::from(done) / f64::from(total)),
                    );
                    pause(60).await;
                }
            }
            Step::Scan(found) => {
                for n in (0..=found).step_by(50) {
                    self.show(
                        &format!("portfolio0 on btc: looking for used addresses, {n} found"),
                        None,
                    );
                    pause(40).await;
                }
            }
        }
    }

    fn show(&self, text: &str, fraction: Option<f64>) {
        self.step.set_text(text);
        self.bar.set_visible(fraction.is_some());
        self.bar.set_fraction(fraction.unwrap_or(0.0));
    }

    /// The question of hw when a scan reaches 1000 used addresses in a
    /// row. A store that lies can report used addresses without end, so a
    /// yes is for a report that is right for the wallet, and a no keeps
    /// nothing of what was found.
    fn ask_to_keep_looking(self: &Rc<Self>) {
        let Some(app) = self.app.upgrade() else {
            return;
        };
        let dialog = adw::AlertDialog::new(
            Some("Keep looking?"),
            Some(
                "The store reports used addresses as far as 1000 past the 25 receiving addresses \
                 the bip84 account of portfolio0 on btc has, and more beyond.\n\n\
                 A store that lies can report this without end.\n\n\
                 If the report is right for this wallet, answer yes. A no stops here, and nothing \
                 of what was found is kept.",
            ),
        );
        dialog.add_responses(&[("no", "No"), ("yes", "Yes, Keep Looking")]);
        dialog.set_close_response("no");
        dialog.set_default_response(Some("no"));
        dialog.set_response_appearance("yes", adw::ResponseAppearance::Suggested);
        let bar = self.clone();
        dialog.connect_response(None, move |_, answer| bar.finish(answer == "yes"));
        dialog.present(Some(&app.window));
    }

    fn finish(self: &Rc<Self>, kept: bool) {
        let Some(app) = self.app.upgrade() else {
            return;
        };
        self.running.set(false);
        self.details.set_reveal_child(false);
        if kept {
            let now = app.data().now;
            app.update(|data| {
                for portfolio in data
                    .wallets
                    .iter_mut()
                    .flat_map(|w| w.portfolios.iter_mut())
                {
                    portfolio.synced = now;
                }
            });
            app.reload();
            app.toast("Synced: 1006 addresses found, 1 transaction and 1 coin updated");
        } else {
            app.toast("The scan stopped there, and nothing of what was found was kept");
        }
        self.refresh();
    }
}

fn steps() -> Vec<Step> {
    vec![
        Step::Plain("Checking the health of the store of btc".into()),
        Step::Plain("Checking the health of the store of bch".into()),
        Step::Counted(
            "portfolio0 on btc: reading balances".into(),
            40,
            " addresses",
        ),
        Step::Counted(
            "portfolio0 on btc: listing transactions".into(),
            12,
            " addresses",
        ),
        Step::Counted("portfolio0 on btc: fetching transactions".into(), 3, ""),
        Step::Scan(1000),
    ]
}
