//! The screenshot mode: with `HW_GUI_SCREENSHOTS=DIR`, the app shows each
//! screen in turn, writes each to a PNG in DIR, and quits. It renders the
//! window itself, so it needs no screenshot tool, and it can run on a
//! display nobody sees. This lets the design be reviewed screen by screen.

use std::path::PathBuf;
use std::rc::Rc;
use std::time::Duration;

use adw::prelude::*;
use gtk::{gdk, glib, graphene, gsk};

use super::send::Step;
use super::{App, Page, about, contacts, preferences, window};
use crate::mock;
use crate::model::{Active, Filter};

const RENT_OF_DECEMBER: &str = "a2cd3280638ce0b9dd7b2470ac91a45c24841f191da20bf4059e8254d79a61a5";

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
        self.shoot("01-overview").await;
        self.pages_and_details("").await;
        self.send().await;
        app.show(Page::Contacts);
        contacts::new_contact(app);
        self.shoot("13-contact-new").await;
        self.close_dialog();
        self.switcher().await;
        self.sync().await;
        preferences::present(app);
        self.shoot("20-preferences").await;
        if let Some(dialog) = app
            .window
            .visible_dialog()
            .and_downcast::<adw::PreferencesDialog>()
        {
            dialog.set_visible_page_name("networks");
        }
        self.shoot("20-preferences-networks").await;
        self.close_dialog();
        about::present(app);
        self.shoot("21-about").await;
        self.close_dialog();

        window::set_style("dark");
        app.show(Page::Overview);
        self.shoot("22-dark-overview").await;
        self.pages_and_details("dark-").await;
        app.show(Page::Send);
        self.fill_send();
        self.send_flow().go(Step::Review);
        self.shoot("dark-send-review").await;
        window::set_style("system");

        app.window.set_default_size(420, 780);
        app.show(Page::Activity);
        self.shoot("30-narrow-activity").await;
    }

    async fn pages_and_details(&self, prefix: &str) {
        let app = &self.app;
        let pages = [
            ("02-activity", Page::Activity),
            ("10-receive", Page::Receive),
            ("11-coins", Page::Coins),
            ("12-contacts", Page::Contacts),
            ("14-tags", Page::Tags),
        ];
        for (name, page) in pages {
            app.show(page);
            self.shoot(&format!("{prefix}{name}")).await;
        }
        app.show_activity(Filter::Untagged);
        self.shoot(&format!("{prefix}03-activity-untagged")).await;
        app.open_transaction(RENT_OF_DECEMBER);
        self.shoot(&format!("{prefix}04-transaction")).await;
        app.reload();
        app.open_transaction(mock::PENDING_RENT);
        self.shoot(&format!("{prefix}05-transaction-pending")).await;
        app.reload();
    }

    fn send_flow(&self) -> Rc<super::send::Flow> {
        self.app
            .send
            .borrow()
            .clone()
            .expect("the send page is built")
    }

    /// Pay the landlord, picked among the contacts offered
    fn fill_send(&self) {
        let flow = self.send_flow();
        let recipient = flow.recipients.borrow()[0].clone();
        recipient.address.set_text("land");
        if let Some((_, row)) = recipient
            .suggestions
            .iter()
            .find(|(_, row)| row.is_visible())
        {
            ActionRowExt::activate(row);
        }
        recipient.amount.set_text("0.0002");
        flow.go(Step::Fee);
    }

    async fn send(&self) {
        self.app.show(Page::Send);
        let flow = self.send_flow();
        let recipient = flow.recipients.borrow()[0].clone();
        recipient.amount.set_text("0.0002");
        recipient.address.set_text("land");
        self.shoot("06-send-recipients").await;
        self.fill_send();
        self.shoot("07-send-fee").await;
        flow.go(Step::Review);
        self.shoot("08-send-review").await;
        flow.sign_and_send();
        self.shoot("09-send-sign").await;
        self.close_dialog();
        flow.sent();
        self.shoot("09-send-done").await;
    }

    async fn switcher(&self) {
        let app = &self.app;
        app.show(Page::Overview);
        let button = app
            .sidebar
            .borrow()
            .as_ref()
            .map(|s| s.switcher_button().clone())
            .expect("the sidebar is built");
        button.popup();
        wait(600).await;
        self.save("15-switcher", button.popover().as_ref()).await;
        button.popdown();
        app.switch_portfolio(Active {
            wallet: 0,
            portfolio: 1,
        });
        self.shoot("16-overview-savings").await;
        app.switch_portfolio(Active {
            wallet: 1,
            portfolio: 0,
        });
        self.shoot("17-overview-empty").await;
        app.switch_portfolio(Active {
            wallet: 0,
            portfolio: 0,
        });
    }

    async fn sync(&self) {
        let app = &self.app;
        app.sync();
        wait(1900).await;
        self.save("18-sync-progress", None).await;
        for _ in 0..50 {
            if app.window.visible_dialog().is_some() {
                break;
            }
            wait(200).await;
        }
        self.shoot("19-sync-question").await;
        self.close_dialog();
        // Its toast leaves before the next screens
        wait(6000).await;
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

/// Where a popover lies over the window: its surface is placed against the
/// surface of the window, and each widget sits in its surface at an offset
fn popover_origin(window: &adw::ApplicationWindow, popover: &gtk::Popover) -> Option<(f32, f32)> {
    let popup = popover.surface()?.downcast::<gdk::Popup>().ok()?;
    let (wx, wy) = window.surface_transform();
    let (px, py) = popover.surface_transform();
    let x = f64::from(popup.position_x()) + px - wx;
    let y = f64::from(popup.position_y()) + py - wy;
    Some((x as f32, y as f32))
}
