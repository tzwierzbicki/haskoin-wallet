//! The screenshot mode: with `HW_GUI_SCREENSHOTS=DIR`, the app shows each
//! screen in turn, writes each to a PNG in DIR, and quits. It renders the
//! window itself, so it needs no screenshot tool, and it can run on a
//! display nobody sees. This lets the design be reviewed screen by screen.

use std::path::PathBuf;
use std::rc::Rc;
use std::time::Duration;

use adw::prelude::*;
use gtk::{glib, graphene, gsk};

use super::network::Tab;
use super::payment::Form;
use super::{App, Page, about, preferences, receive, shortcuts, window};
use crate::model::{Active, CoinState, Network, Unit};

/// Show each screen, write it to a PNG file in `dir`, then quit
pub fn tour(app: Rc<App>, dir: PathBuf) {
    // Transitions end at once, so each capture shows a screen at rest
    if let Some(settings) = gtk::Settings::default() {
        settings.set_gtk_enable_animations(false);
    }
    glib::spawn_future_local(async move {
        let tour = Tour { app, dir };
        tour.run().await;
        if let Some(application) = tour.app.window.application() {
            application.quit();
        }
    });
}

struct Tour {
    app: Rc<App>,
    dir: PathBuf,
}

async fn wait(ms: u64) {
    glib::timeout_future(Duration::from_millis(ms)).await;
}

impl Tour {
    async fn run(&self) {
        let app = &self.app;
        window::set_style("light");
        wait(800).await;
        self.shoot("01-summary").await;
        if let Some(breakdown) = app
            .page_state()
            .and_then(|s| s.downcast::<gtk::Expander>().ok())
        {
            breakdown.set_expanded(true);
            self.shoot("01-summary-balances").await;
            breakdown.set_expanded(false);
            wait(100).await;
        }
        super::summary::show_months(app, Network::Btc);
        self.shoot("01-monthly-figures").await;
        self.close_dialog();
        self.scroll_to_end();
        self.shoot("01-summary-activity").await;
        self.network_views().await;
        self.payment("08-payment", true).await;
        receive::present(app);
        self.shoot("10-receive").await;
        self.close_dialog();
        for (name, page) in [
            ("11-contacts", Page::Contacts),
            ("12-tags", Page::Tags),
            ("13-reports", Page::Reports),
        ] {
            app.show(page);
            self.shoot(name).await;
        }
        preferences::present(app);
        self.shoot("14-preferences").await;
        if let Some(dialog) = app
            .window
            .visible_dialog()
            .and_downcast::<adw::PreferencesDialog>()
        {
            dialog.set_visible_page_name("networks");
        }
        self.shoot("14-preferences-networks").await;
        self.close_dialog();
        self.switcher().await;
        self.sync().await;
        shortcuts::present(app);
        self.shoot("18-shortcuts").await;
        self.close_dialog();
        about::present(app);
        self.shoot("19-about").await;
        self.close_dialog();

        window::set_style("dark");
        app.show(Page::Summary);
        self.shoot("20-dark-summary").await;
        self.transactions("21-dark-transactions", "rent of December")
            .await;
        self.payment("22-dark-payment", false).await;
        window::set_style("light");

        // The widths of the columns hold the figures in sat too
        app.set_unit(Unit::Sat);
        self.transactions("25-unit-sat", "rent of December").await;
        app.set_unit(Unit::Coin);

        app.window.set_default_size(900, 840);
        wait(400).await;
        app.ledger.borrow_mut().tab = Tab::Transactions;
        app.show(Page::Network(Network::Btc));
        app.select(&format!("tx:{}", self.txid_of("rent of December")));
        app.panes.fold_inspector();
        self.shoot("23-narrow-transactions").await;
        app.reveal_details();
        self.shoot("24-narrow-inspector").await;
        self.compact().await;
    }

    /// The smallest window must still offer review and export when
    /// both side panes are folded.
    async fn compact(&self) {
        let app = &self.app;
        app.panes.fold_inspector();
        app.window.set_default_size(640, 480);
        wait(400).await;
        app.show(Page::Summary);
        self.shoot("26-compact-summary").await;
        self.scroll_to_end();
        self.shoot("26-compact-recent").await;
        app.ledger.borrow_mut().tab = Tab::Coins;
        app.show(Page::Network(Network::Btc));
        app.focus_search();
        self.shoot("27-compact-search").await;
        self.payment("28-compact-payment", false).await;
        app.reveal_details();
        self.shoot("28-compact-totals").await;
        app.show(Page::Reports);
        self.shoot("29-compact-reports").await;
    }

    /// The ledger of Bitcoin with a transaction selected, a pending one,
    /// the filter Pending, the coins and the addresses, then Bitcoin Cash
    async fn network_views(&self) {
        let app = &self.app;
        self.transactions("02-transactions", "rent of December")
            .await;
        app.compact_rows.set(true);
        self.transactions("02-compact-rows", "rent of December")
            .await;
        app.compact_rows.set(false);
        self.transactions("03-transaction-pending", "rent of January")
            .await;
        app.ledger.borrow_mut().filter = 3;
        app.show(Page::Network(Network::Btc));
        self.shoot("04-filter-pending").await;
        app.ledger.borrow_mut().filter = 0;
        app.ledger.borrow_mut().tab = Tab::Coins;
        app.show(Page::Network(Network::Btc));
        app.select(&self.coin_locked_by_tx());
        self.shoot("05-coins").await;
        app.ledger.borrow_mut().tab = Tab::Addresses;
        app.show(Page::Network(Network::Btc));
        app.select("addr:bc1q74rr85p6g48nxuzsh9cc6q0m4jqfuyg0wxjaar");
        self.shoot("06-addresses").await;
        app.ledger.borrow_mut().tab = Tab::Transactions;
        app.show(Page::Network(Network::Bch));
        self.shoot("07-bitcoin-cash").await;
    }

    async fn transactions(&self, name: &str, label: &str) {
        let app = &self.app;
        app.ledger.borrow_mut().tab = Tab::Transactions;
        app.show(Page::Network(Network::Btc));
        app.select(&format!("tx:{}", self.txid_of(label)));
        self.shoot(name).await;
    }

    /// The key of the first coin a pending transaction spends
    fn coin_locked_by_tx(&self) -> String {
        let portfolio = self.app.portfolio();
        portfolio
            .coins
            .iter()
            .find(|c| c.state() == CoinState::LockedByTx)
            .map(|c| format!("coin:{}:{}", c.txid, c.index))
            .unwrap_or_default()
    }

    /// Scroll the page on screen to its end
    fn scroll_to_end(&self) {
        let page = self.app.view.borrow().as_ref().map(|v| v.widget.clone());
        if let Some(scrolled) = page
            .and_downcast::<adw::BreakpointBin>()
            .and_then(|bin| bin.child())
            .and_downcast::<gtk::ScrolledWindow>()
        {
            let adjustment = scrolled.vadjustment();
            adjustment.set_value(adjustment.upper());
        }
    }

    /// The id of the transaction of a label
    fn txid_of(&self, label: &str) -> String {
        let portfolio = self.app.portfolio();
        portfolio
            .transactions
            .iter()
            .find(|tx| tx.label.as_deref() == Some(label))
            .map(|tx| tx.id.clone())
            .unwrap_or_default()
    }

    /// New Payment filled in, then the dialog that signs and sends it
    async fn payment(&self, name: &str, sign: bool) {
        let app = &self.app;
        app.show(Page::Payment(Network::Btc));
        let Some(form) = app.page_state().and_then(|s| s.downcast::<Form>().ok()) else {
            eprintln!("No form on the page New Payment");
            return;
        };
        let amount = form.fill_example();
        self.shoot(name).await;
        if sign {
            // The largest single amount fits in sat. Adding the fee and
            // the second recipient must not wrap into an affordable total.
            amount.set_text("184467440737.09551615");
            assert!(
                form.review_payment().is_none(),
                "an oversized payment cannot reach review"
            );
            amount.set_text("1");
            self.shoot("08-payment-over-limit").await;
            amount.set_text("0.006");
            let proceed = form
                .review_payment()
                .expect("the sample payment can be reviewed");
            self.shoot("09-payment-review").await;
            proceed.emit_clicked();
            self.shoot("09-sign").await;
            self.close_dialog();
            let offered = form.suggest_example();
            wait(500).await;
            self.save("08-payment-contacts", Some(&offered)).await;
            offered.popdown();
        }
    }

    async fn switcher(&self) {
        let app = &self.app;
        app.show(Page::Summary);
        let button = app
            .navigation
            .get()
            .map(|n| n.switcher_button().clone())
            .expect("the navigation is built");
        button.popup();
        wait(600).await;
        self.save("15-switcher", button.popover().as_ref()).await;
        button.popdown();
        app.switch_portfolio(Active {
            wallet: 0,
            portfolio: 1,
        });
        self.shoot("15-summary-savings").await;
        app.switch_portfolio(Active {
            wallet: 1,
            portfolio: 0,
        });
        self.shoot("15-summary-empty").await;
        app.switch_portfolio(Active {
            wallet: 0,
            portfolio: 0,
        });
        // The toasts of the switches leave, one after the other, before
        // the next screens
        wait(15500).await;
    }

    async fn sync(&self) {
        let app = &self.app;
        app.sync();
        wait(2300).await;
        self.save("16-sync-progress", None).await;
        for _ in 0..60 {
            if app.window.visible_dialog().is_some() {
                break;
            }
            wait(200).await;
        }
        self.shoot("17-sync-question").await;
        self.close_dialog();
        wait(5000).await;
    }

    fn close_dialog(&self) {
        if let Some(dialog) = self.app.window.visible_dialog() {
            dialog.close();
        }
    }

    /// Let the screen lay out, then capture it
    async fn shoot(&self, name: &str) {
        wait(500).await;
        self.save(name, None).await;
    }

    /// Render the window, and a popover over it, to a PNG. A window with a
    /// redraw pending draws nothing: the next frames draw it.
    async fn save(&self, name: &str, popover: Option<&gtk::Popover>) {
        for _ in 0..30 {
            if let Some(node) = self.draw(popover) {
                self.write(name, &node);
                return;
            }
            wait(50).await;
        }
        eprintln!("Nothing drawn for {name}");
    }

    fn draw(&self, popover: Option<&gtk::Popover>) -> Option<gsk::RenderNode> {
        let window = &self.app.window;
        let (w, h) = (f64::from(window.width()), f64::from(window.height()));
        let snapshot = gtk::Snapshot::new();
        gtk::WidgetPaintable::new(Some(window)).snapshot(&snapshot, w, h);
        if let Some((popover, (x, y))) =
            popover.and_then(|p| popover_origin(window, p).map(|at| (p, at)))
        {
            snapshot.save();
            snapshot.translate(&graphene::Point::new(x, y));
            let (pw, ph) = (popover.width() as f64, popover.height() as f64);
            gtk::WidgetPaintable::new(Some(popover)).snapshot(&snapshot, pw, ph);
            snapshot.restore();
        }
        snapshot.to_node()
    }

    fn write(&self, name: &str, node: &gsk::RenderNode) {
        let window = &self.app.window;
        let (w, h) = (window.width() as f32, window.height() as f32);
        let renderer = gsk::CairoRenderer::new();
        if renderer
            .realize_for_display(&WidgetExt::display(window))
            .is_err()
        {
            eprintln!("No renderer for {name}");
            return;
        }
        let texture = renderer.render_texture(node, Some(&graphene::Rect::new(0.0, 0.0, w, h)));
        renderer.unrealize();
        let path = self.dir.join(format!("{name}.png"));
        if let Err(error) = texture.save_to_png(&path) {
            eprintln!("Cannot write {}: {error}", path.display());
        }
    }
}

/// Where a popover lies over the window: under the button it points from,
/// its arrow on the middle of the button. The surface of a popover does
/// not say where it is on a display with no window manager.
fn popover_origin(window: &adw::ApplicationWindow, popover: &gtk::Popover) -> Option<(f32, f32)> {
    let parent = popover.parent()?;
    let bounds = parent.compute_bounds(window)?;
    let x = bounds.x() + bounds.width() / 2.0 - popover.width() as f32 / 2.0;
    Some((x.max(0.0), bounds.y() + bounds.height()))
}
