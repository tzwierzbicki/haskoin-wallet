//! One worker owns hw and its pipes. GTK only receives events and sends
//! explicit user choices. Keep the window alive until the child is reaped.

use super::{Status, detail, progress::ProgressView, results, summary};
use crate::{
    screens::{failure, wrapped},
    state::Problem,
};
use adw::prelude::*;
use futures_util::StreamExt;
use gtk::{gio, glib};
use hw_client::{Client, Error, SyncControl, SyncEvent, SyncResult, SyncStep};
use std::{
    cell::{Cell, RefCell},
    rc::Rc,
    sync::mpsc,
};

struct Session {
    control: mpsc::Sender<SyncControl>,
    status: Rc<Status>,
    view: RefCell<ProgressView>,
    dialog: adw::Dialog,
    waiting: Cell<bool>,
    stopping: Cell<bool>,
}

impl Session {
    fn new(control: mpsc::Sender<SyncControl>, status: Rc<Status>) -> Rc<Self> {
        let view = ProgressView::new();
        let stop = gtk::Button::with_label("Stop");
        let bar = adw::HeaderBar::new();
        bar.pack_start(&stop);
        let toolbar = adw::ToolbarView::new();
        toolbar.add_top_bar(&bar);
        toolbar.set_content(Some(&view.widget));
        let dialog = adw::Dialog::builder()
            .title("Sync")
            .content_width(530)
            .content_height(412)
            .child(&toolbar)
            .build();
        let session = Rc::new(Self {
            control,
            status,
            dialog,
            view: RefCell::new(view),
            waiting: Cell::new(false),
            stopping: Cell::new(false),
        });
        stop.connect_clicked(glib::clone!(
            #[weak]
            session,
            move |_| session.stop(false)
        ));
        // Details can normally close without interrupting sync. Only a
        // pending question interprets dismissal as an end of input.
        session.dialog.connect_close_attempt(glib::clone!(
            #[weak]
            session,
            move |_| session.stop(true)
        ));
        session.status.start(&session.dialog);
        session
    }

    fn question(
        self: &Rc<Self>,
        window: &adw::ApplicationWindow,
        question: hw_client::ScanQuestion,
    ) {
        if self.stopping.get() {
            return;
        }
        self.waiting.set(true);
        self.status.waiting();
        self.dialog.set_can_close(false);
        self.dialog.present(Some(window));
        let id = question.id;
        let session = Rc::downgrade(self);
        self.view.borrow_mut().ask(&question, move |yes| {
            if let Some(session) = session.upgrade()
                && session.waiting.replace(false)
            {
                session.view.borrow_mut().answered();
                session.dialog.set_can_close(true);
                session.dialog.force_close();
                session.status.resume();
                let _ = session.control.send(SyncControl::Answer { id, yes });
            }
        });
    }

    fn stop(&self, close: bool) {
        if self.stopping.replace(true) {
            return;
        }
        let command = if self.waiting.replace(false) && close {
            SyncControl::CloseInput
        } else {
            SyncControl::Stop
        };
        self.view.borrow_mut().stopping();
        self.status.stopping();
        if self.dialog.is_mapped() {
            self.dialog.force_close();
        }
        let _ = self.control.send(command);
    }
}

pub async fn run(window: &adw::ApplicationWindow, client: Client, status: Rc<Status>) {
    if !window.is_visible() {
        return;
    }
    let _hold = window.application().map(|app| app.hold());
    let (control, commands) = mpsc::channel();
    let session = Session::new(control, status.clone());
    let on_stop = status.stop.connect_clicked(glib::clone!(
        #[weak]
        session,
        move |_| session.stop(false)
    ));
    let on_close = window.connect_unrealize(glib::clone!(
        #[weak]
        session,
        move |_| session.stop(false)
    ));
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
                if !session.stopping.get() && !session.waiting.get() {
                    status.step(&step);
                    session.view.borrow_mut().update(step);
                }
            }
            SyncEvent::Notice(text) => {
                session.view.borrow_mut().notice(&text);
                notices.push(text);
            }
            SyncEvent::Question(question) => session.question(window, question),
        }
    }
    let outcome = worker.await;
    window.disconnect(on_close);
    status.stop.disconnect(on_stop);
    if session.dialog.is_mapped() {
        session.dialog.force_close();
    }
    if !window.is_visible() {
        return;
    }
    let outcome = match outcome {
        Ok(result) => result.map_err(Problem::from),
        Err(_) => Err("The sync worker stopped.".into()),
    };
    let (dialog, warning) = match outcome {
        Ok(result) => (
            results(&result, &notices),
            result_warning(&result, &notices),
        ),
        Err(error) => {
            let warning = if sending {
                Some("A payment may have been sent again")
            } else if matches!(error, Problem::Wallet(Error::Stopped)) && notices.is_empty() {
                None
            } else {
                Some("See details")
            };
            (interrupted(error, sending, &notices), warning)
        }
    };
    status.finish(dialog, warning);
}

fn result_warning(result: &SyncResult, notices: &[String]) -> Option<&'static str> {
    if !result.failed.is_empty() || result.synced.is_empty() {
        return Some("See details");
    }
    if result.synced.iter().any(|pool| {
        pool.conflicted > 0 || !pool.not_published.is_empty() || !pool.not_listed.is_empty()
    }) {
        return Some("Review pending payments");
    }
    if result.contacts_held > 0
        || !notices.is_empty()
        || result
            .synced
            .iter()
            .any(|pool| !pool.token_coins.is_empty() || !pool.locks_moved.is_empty())
    {
        return Some("Review notices");
    }
    if result.synced.iter().any(|pool| pool.rebroadcast > 0) {
        return Some("Payment sent again");
    }
    None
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
