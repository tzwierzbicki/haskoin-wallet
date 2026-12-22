//! The fake sync of the prototype. It plays the steps a sync of hw goes
//! through in the status bar, one at a time, with a bar when the step
//! knows its total, then asks the question hw asks when a store reports
//! too many used addresses.

use std::rc::Rc;
use std::time::Duration;

use adw::prelude::*;
use gtk::glib;

use super::App;
use super::status::StatusBar;

/// A step of a sync, as the status line of hw tells it
enum Step {
    Plain(&'static str),
    /// A task that counts its work: its name, its total, what it counts
    Counted(&'static str, u32, &'static str),
    /// The scan past the last used address, counting what it finds
    Scan(u32),
}

const STEPS: [Step; 6] = [
    Step::Plain("Checking the health of the store of btc"),
    Step::Plain("Checking the health of the store of bch"),
    Step::Counted("portfolio0 on btc: reading balances", 40, " addresses"),
    Step::Counted("portfolio0 on btc: listing transactions", 12, " addresses"),
    Step::Counted("portfolio0 on btc: fetching transactions", 3, ""),
    Step::Scan(1000),
];

/// Play the steps of a sync in the status bar, unless one runs already
pub fn start(app: &Rc<App>, bar: &Rc<StatusBar>) {
    if bar.running.replace(true) {
        return;
    }
    let (app, bar) = (app.clone(), bar.clone());
    glib::spawn_future_local(async move {
        for step in &STEPS {
            play(&bar, step).await;
        }
        ask_to_keep_looking(&app, &bar);
    });
}

async fn pause(ms: u64) {
    glib::timeout_future(Duration::from_millis(ms)).await;
}

async fn play(bar: &StatusBar, step: &Step) {
    match *step {
        Step::Plain(text) => {
            bar.show_step(text, None);
            pause(700).await;
        }
        Step::Counted(text, total, what) => {
            let stride = (total as usize / 12).max(1);
            for done in (0..=total).step_by(stride).chain([total]) {
                let fraction = f64::from(done) / f64::from(total);
                bar.show_step(&format!("{text}, {done}/{total}{what}"), Some(fraction));
                pause(60).await;
            }
        }
        Step::Scan(found) => {
            for n in (0..=found).step_by(50) {
                let text = format!("portfolio0 on btc: looking for used addresses, {n} found");
                bar.show_step(&text, None);
                pause(40).await;
            }
        }
    }
}

/// The question of hw when a scan reaches 1000 used addresses in a row.
/// A store that lies can report used addresses without end, so a yes is
/// for a report that is right for the wallet, and a no keeps nothing of
/// what was found.
fn ask_to_keep_looking(app: &Rc<App>, bar: &Rc<StatusBar>) {
    let dialog = adw::AlertDialog::new(
        Some("Keep Looking?"),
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
    let (weak, bar) = (Rc::downgrade(app), bar.clone());
    dialog.connect_response(None, move |_, answer| {
        bar.running.set(false);
        if let Some(app) = weak.upgrade() {
            finish(&app, answer == "yes");
        }
    });
    dialog.present(Some(&app.window));
}

fn finish(app: &Rc<App>, kept: bool) {
    if kept {
        app.update(|data| {
            let now = data.now;
            for portfolio in data.wallets.iter_mut().flat_map(|w| &mut w.portfolios) {
                portfolio.synced = now;
            }
        });
        app.toast("Synced: 1006 addresses found, 1 transaction and 1 coin updated");
    } else {
        app.refresh();
        app.toast("The scan stopped there, and nothing of what was found was kept");
    }
}
