//! One worker owns hw and its pipes. GTK only receives events and sends
//! explicit user choices. Keep the window alive until the child is reaped.

use super::{detail, progress::ProgressView, results, summary};
use crate::{
    screens::{failure, wrapped},
    state::Problem,
};
use adw::prelude::*;
use futures_util::StreamExt;
use gtk::gio;
use hw_client::{Client, Error, SyncControl, SyncEvent, SyncStep};
use std::{
    cell::{Cell, RefCell},
    rc::Rc,
    sync::mpsc,
};

/// Return true whenever a sync was attempted. Even an interrupted process
/// may have committed or sent a pending transaction before it stopped.
pub async fn start(window: &adw::ApplicationWindow, client: Client) -> bool {
    let confirm = adw::AlertDialog::new(
        Some("Sync all wallets?"),
        Some(
            "hw will check all portfolios with their configured servers. If a server no longer lists a pending payment you sent, hw may send it again.",
        ),
    );
    confirm.add_responses(&[("cancel", "Cancel"), ("sync", "Sync")]);
    confirm.set_default_response(Some("cancel"));
    confirm.set_close_response("cancel");
    confirm.set_response_appearance("sync", adw::ResponseAppearance::Suggested);
    if confirm.choose_future(Some(window)).await != "sync" {
        return false;
    }
    run(window, client).await;
    true
}

struct Session {
    control: mpsc::Sender<SyncControl>,
    view: RefCell<ProgressView>,
    waiting: Cell<bool>,
    stopping: Cell<bool>,
}

impl Session {
    fn question(self: &Rc<Self>, question: hw_client::ScanQuestion) {
        if self.stopping.get() {
            return;
        }
        self.waiting.set(true);
        let id = question.id;
        let session = Rc::downgrade(self);
        self.view.borrow_mut().ask(&question, move |yes| {
            if let Some(session) = session.upgrade()
                && session.waiting.replace(false)
            {
                session.view.borrow_mut().answered();
                let _ = session.control.send(SyncControl::Answer { id, yes });
            }
        });
    }

    fn stop(&self, close: bool) {
        if self.stopping.replace(true) {
            return;
        }
        // Dismissing a question ends input. Only an explicit No declines.
        let command = if self.waiting.replace(false) && close {
            SyncControl::CloseInput
        } else {
            SyncControl::Stop
        };
        self.view.borrow_mut().stopping();
        let _ = self.control.send(command);
    }

    fn dialog(self: &Rc<Self>) -> adw::Dialog {
        let stop = gtk::Button::with_label("Stop");
        let bar = adw::HeaderBar::new();
        bar.pack_start(&stop);
        let toolbar = adw::ToolbarView::new();
        toolbar.add_top_bar(&bar);
        toolbar.set_content(Some(&self.view.borrow().widget));
        let dialog = adw::Dialog::builder()
            .title("Sync")
            .content_width(620)
            .content_height(520)
            .can_close(false)
            .child(&toolbar)
            .build();
        let session = self.clone();
        stop.connect_clicked(move |button| {
            button.set_sensitive(false);
            session.stop(false);
        });
        let session = self.clone();
        dialog.connect_close_attempt(move |_| {
            stop.set_sensitive(false);
            session.stop(true);
        });
        dialog
    }
}

async fn run(window: &adw::ApplicationWindow, client: Client) {
    let _hold = window.application().map(|app| app.hold());
    let (control, commands) = mpsc::channel();
    let session = Rc::new(Session {
        control,
        view: RefCell::new(ProgressView::new()),
        waiting: Cell::new(false),
        stopping: Cell::new(false),
    });
    let progress = session.dialog();
    progress.present(Some(window));
    let on_close = window.connect_unrealize({
        let session = session.clone();
        move |_| session.stop(false)
    });

    let (events, mut incoming) = futures_channel::mpsc::unbounded();
    let worker = gio::spawn_blocking(move || {
        client.sync(&commands, move |event| {
            let _ = events.unbounded_send(event);
        })
    });
    let mut notices = vec![];
    let mut sending = false;
    while let Some(event) = incoming.next().await {
        match event {
            SyncEvent::Progress(step) => {
                sending |= matches!(step.step, SyncStep::SendingAgain);
                session.view.borrow_mut().update(step);
            }
            SyncEvent::Notice(text) => {
                session.view.borrow_mut().notice(&text);
                notices.push(text);
            }
            SyncEvent::Question(question) => session.question(question),
        }
    }
    let outcome = worker.await;
    window.disconnect(on_close);
    progress.force_close();
    if !window.is_visible() {
        return;
    }
    let dialog = match outcome {
        Ok(Ok(result)) => results(&result, &notices),
        Ok(Err(error)) => interrupted(error.into(), sending, &notices),
        Err(_) => interrupted("The sync worker stopped.".into(), sending, &notices),
    };
    dialog.present(Some(window));
}

fn interrupted(problem: Problem, sending: bool, notices: &[String]) -> adw::Dialog {
    let body = gtk::Box::new(gtk::Orientation::Vertical, 0);
    let row = gtk::Box::new(gtk::Orientation::Vertical, 12);
    row.add_css_class("portfolio-row");
    let title = if matches!(problem, Problem::Wallet(Error::Stopped)) {
        detail(
            &row,
            "hw may already have saved changes. Check the refreshed balances and transactions.",
        );
        "Sync stopped"
    } else {
        detail(&row, &problem.detail());
        failure::title(&problem, "Could not complete sync")
    };
    if sending {
        row.append(&wrapped(
            "hw may already have sent a pending payment again. Check pending payments and transaction history before taking further action.",
            "warning",
        ));
    }
    body.append(&row);
    for text in notices {
        body.append(&wrapped(text, "notice"));
    }
    summary(title, &body)
}
