//! A transaction in the inspector: the fields of the transaction view of
//! hw, its label and tags to edit, its entries, and the actions that fit
//! it. Signing is simulated with the same demo wallet as New Payment.

use std::rc::Rc;

use adw::prelude::*;

use super::App;
use super::entries::entries;
use super::widgets::{
    self, Fields, button, copy_button, hbox, inspector_head, inspector_part, label, markup, pair,
    status_line, vbox,
};
use crate::format;
use crate::model::{Direction, Status, Transaction};

/// Show a transaction in the inspector, with the actions that fit it
pub fn inspect(app: &Rc<App>, id: &str) {
    let Some(tx) = app.portfolio().transaction(id).cloned() else {
        return inspect_nothing(app);
    };
    let body = vbox(0);
    body.add_css_class("transaction-inspector");
    body.append(&overview(app, &tx));
    body.append(&inspector_part("Accounting", &accounting(app, &tx)));
    body.append(&technical(app, &tx));
    app.set_selected_tx(Some(id));
    let title = if tx.status.is_pending() {
        "Pending"
    } else {
        "Transaction"
    };
    app.show_details(title, &body, &action_buttons(&tx));
}

fn technical(app: &Rc<App>, tx: &Transaction) -> gtk::Expander {
    let technical = gtk::Expander::new(Some("Technical details"));
    technical.add_css_class("transaction-technical");
    let expanded = vbox(14);
    expanded.add_css_class("transaction-technical-body");
    expanded.append(&technical_fields(app, tx).widget);
    expanded.append(&label("Entries", &["heading"]));
    expanded.append(&entries(app, tx));
    technical.set_child(Some(&expanded));
    technical
}

/// Say in the inspector that no transaction is selected
pub fn inspect_nothing(app: &App) {
    app.set_selected_tx(None);
    let note = label("No transaction is selected.", &["dim-label"]);
    note.add_css_class("inspector-note");
    app.show_details("Transaction", &note, &[]);
}

/// The portfolio amount and status, followed by who paid or received it
/// and when.
fn overview(app: &App, tx: &Transaction) -> gtk::Box {
    let data = app.data();
    let title = data.title_of(app.active(), tx);
    let direction = label(tx.direction.word(), &["transaction-direction"]);
    let sign = match tx.direction {
        Direction::Incoming => "+",
        Direction::Outgoing | Direction::Internal => "−",
    };
    let amount = markup(
        &format!(
            "{sign}{} <span alpha=\"75%\">{}</span>",
            format::figure_markup(tx.amount, app.unit()),
            format::unit_name(app.unit(), tx.network),
        ),
        &["numeric", "transaction-amount"],
    );
    if tx.direction == Direction::Incoming {
        amount.add_css_class("ledger-incoming");
    }
    let amount_group = vbox(4);
    amount_group.append(&direction);
    amount_group.append(&amount);
    let head = inspector_head(&title, &amount_group);
    let status = status_line(tx.status);
    status.add_css_class("transaction-status");
    status.set_halign(gtk::Align::Start);
    head.append(&status);
    let fields = Fields::new();
    let counterpart_role = match tx.direction {
        Direction::Incoming => "Sender",
        Direction::Outgoing | Direction::Internal => "Recipient",
    };
    if tx.direction == Direction::Outgoing && tx.to.len() > 1 {
        fields.widget("Recipients", &recipients(app, tx));
    } else if let Some(address) = tx.other_address() {
        let counterpart = vbox(3);
        let address_line = widgets::mono_label(address);
        if let Some(contact) = data.contact_at(address) {
            counterpart.append(&label(&contact.name, &[]));
            address_line.add_css_class("transaction-contact-address");
        }
        counterpart.append(&address_line);
        fields.widget(counterpart_role, &counterpart);
    }
    fields.text("Date", &format::date_time(tx.time));
    head.append(&fields.widget);
    head
}

/// How much moved, how much the portfolio pays in fees, and the fields
/// the accountant can edit.
fn accounting(app: &Rc<App>, tx: &Transaction) -> gtk::Box {
    let fields = Fields::new();
    fields.widget("Label", &label_entry(app, tx));
    fields.widget("Tags", &tags(app, tx, true));

    fields.widget.append(&breakdown(app, tx));
    fields.widget
}

fn breakdown(app: &App, tx: &Transaction) -> gtk::Box {
    let amount = |sat| format::amount(sat, app.unit(), tx.network);
    let summary = vbox(6);
    summary.add_css_class("transaction-breakdown");
    let fee = amount(tx.fee);
    let debit = if tx.status.is_pending() {
        "Total debit"
    } else {
        "Total spent"
    };
    match tx.direction {
        Direction::Incoming => {
            summary.append(&amount_row("Sender’s fee", &fee, false));
            summary.append(&amount_row("Received", &amount(tx.amount), true));
        }
        Direction::Outgoing => {
            let payment = amount(tx.amount.saturating_sub(tx.fee));
            summary.append(&amount_row("Payment", &payment, false));
            summary.append(&amount_row("Network fee", &fee, false));
            summary.append(&amount_row(debit, &amount(tx.amount), true));
        }
        Direction::Internal => {
            let transferred = amount(tx.to.iter().map(|line| line.amount).sum());
            summary.append(&amount_row("Transferred", &transferred, false));
            summary.append(&amount_row("Network fee", &fee, false));
            summary.append(&amount_row(debit, &amount(tx.amount), true));
        }
    }
    summary
}

fn amount_row(name: &str, value: &str, total: bool) -> gtk::Box {
    let row = hbox(8);
    row.append(&label(name, &[]));
    row.append(&widgets::spacer());
    row.append(&label(value, &["numeric"]));
    if total {
        row.add_css_class("transaction-total");
    }
    row
}

/// Keep all the identifiers and chain fields available for inspection
/// and for the review before signing.
fn technical_fields(app: &Rc<App>, tx: &Transaction) -> Fields {
    let fields = Fields::new();
    let (name, what) = if tx.status == Status::NotSigned {
        ("NoSigHash", "nosigHash")
    } else {
        ("Txid", "txid")
    };
    let id = widgets::mono_label(&tx.id);
    fields.with_button(name, &id, &copy_button(app, &tx.id, what));
    let block = app.data().block_of(tx);
    let block = block.map_or_else(|| "—".into(), |height| height.to_string());
    pair(
        &fields,
        ("Block", &block),
        ("Fee rate", &format::fee_rate(tx.fee_rate())),
    );
    pair(
        &fields,
        ("Size", &format!("{} vB", tx.vsize)),
        ("Lock time", &lock_time(tx)),
    );
    let kinds: Vec<&str> = tx.kinds.iter().map(|k| k.name()).collect();
    pair(
        &fields,
        ("Short id", format::short_id(&tx.id)),
        ("Types", &kinds.join(", ")),
    );
    fields
}

fn lock_time(tx: &Transaction) -> String {
    if tx.lock_time == 0 {
        "none".into()
    } else {
        format!("block {}", tx.lock_time)
    }
}

/// The label in an entry: Enter saves it
fn label_entry(app: &Rc<App>, tx: &Transaction) -> gtk::Entry {
    let entry = gtk::Entry::builder()
        .text(tx.label.as_deref().unwrap_or_default())
        .placeholder_text("No label")
        .build();
    entry.set_tooltip_text(Some("Press Enter to save the label"));
    let (weak, id) = (Rc::downgrade(app), tx.id.clone());
    entry.connect_activate(move |entry| {
        let Some(app) = weak.upgrade() else { return };
        let label = entry.text().trim().to_string();
        app.update_portfolio(|p| {
            if let Some(tx) = p.transaction_mut(&id) {
                tx.label = (!label.is_empty()).then_some(label);
            }
        });
        app.toast("The label is saved");
    });
    entry
}

/// The tags of the transaction, and a menu to add one
fn tags(app: &Rc<App>, tx: &Transaction, editable: bool) -> gtk::Box {
    let line = hbox(12);
    line.append(&widgets::tag_chips(app, &app.data().tags_of(tx)));
    if !editable {
        return line;
    }
    let choices = vbox(0);
    let names: Vec<String> = app
        .data()
        .tags
        .iter()
        .map(|t| t.name.clone())
        .filter(|t| !tx.tags.contains(t))
        .collect();
    let menu = gtk::MenuButton::builder()
        .icon_name("list-add-symbolic")
        .tooltip_text("Add a Tag")
        .build();
    menu.add_css_class("flat");
    menu.set_valign(gtk::Align::Center);
    for name in names {
        let choice = gtk::Button::builder()
            .child(&widgets::tag_chip(app, &name))
            .build();
        choice.add_css_class("flat");
        let (weak, id) = (Rc::downgrade(app), tx.id.clone());
        choice.connect_clicked(move |_| {
            let Some(app) = weak.upgrade() else { return };
            app.update_portfolio(|p| {
                if let Some(tx) = p.transaction_mut(&id) {
                    tx.tags.push(name.clone());
                }
            });
            app.toast(&format!("The transaction is tagged {name}"));
        });
        choices.append(&choice);
    }
    menu.set_popover(Some(&gtk::Popover::builder().child(&choices).build()));
    line.append(&widgets::spacer());
    line.append(&menu);
    line
}

/// The actions that fit a transaction, by the names of their actions
pub fn actions_for(tx: &Transaction) -> Vec<&'static str> {
    match (tx.status, tx.direction) {
        (Status::NotSigned, _) => vec!["sign", "export", "delete"],
        (Status::Signed, _) => vec!["send", "export", "delete"],
        (Status::Unconfirmed, Direction::Outgoing) => vec!["bump-fee"],
        _ => Vec::new(),
    }
}

/// The buttons of the actions that fit, for the bar of the inspector
fn action_buttons(tx: &Transaction) -> Vec<gtk::Button> {
    actions_for(tx)
        .into_iter()
        .map(|name| {
            let (text, classes, keys): (&str, &[&str], &str) = match name {
                "sign" => ("Sign…", &["suggested-action"], "Ctrl+Shift+S"),
                "send" => ("Send", &["suggested-action"], "Ctrl+Enter"),
                "export" => ("Export…", &[], "Ctrl+E"),
                "bump-fee" => ("Bump Fee…", &[], "Ctrl+B"),
                _ => ("Delete…", &["destructive-action"], "Ctrl+Delete"),
            };
            let action = button(text, classes);
            action.set_action_name(Some(&format!("win.{name}")));
            action.set_tooltip_text(Some(keys));
            action
        })
        .collect()
}

/// Name every destination and show the full address next to its amount.
fn recipients(app: &App, tx: &Transaction) -> gtk::Box {
    let rows = vbox(12);
    for line in &tx.to {
        let row = vbox(3);
        let data = app.data();
        let name = data
            .contact_at(&line.address)
            .map_or("Not in the address book", |c| c.name.as_str());
        let title = label(name, &["heading"]);
        title.set_wrap(true);
        title.set_wrap_mode(gtk::pango::WrapMode::WordChar);
        title.set_hexpand(true);
        let first = hbox(8);
        first.append(&title);
        first.append(&widgets::amount(line.amount, app.unit(), tx.network));
        row.append(&first);
        let address = widgets::mono_label(&line.address);
        address.add_css_class("subtle");
        row.append(&address);
        rows.append(&row);
    }
    rows
}

/// Payment review starts with the destinations and cost. The transaction
/// inputs, change, paths and identifiers are available below them.
fn review(app: &Rc<App>, tx: &Transaction) -> gtk::Widget {
    let body = vbox(0);
    let account = hbox(8);
    account.append(&gtk::Image::from_paintable(Some(&widgets::network_icon(
        tx.network,
    ))));
    account.append(&label(tx.network.chain(), &["heading"]));
    account.append(&label(&app.portfolio().name, &["subtle"]));
    account.append(&widgets::spacer());
    account.append(&label(&format::date_time(tx.time), &["subtle", "numeric"]));
    body.append(&inspector_head(
        &app.data().title_of(app.active(), tx),
        &account,
    ));
    let recipients = recipients(app, tx);
    recipients.append(&breakdown(app, tx));
    body.append(&inspector_part("Recipients", &recipients));
    body.append(&inspector_part("Tags", &tags(app, tx, false)));
    body.append(&technical(app, tx));
    body.upcast()
}

/// Keep the signing decision separate from editing. This demo accepts
/// no credentials and only changes the transaction in memory.
pub fn review_dialog(
    app: &Rc<App>,
    tx: Transaction,
    draft: bool,
    proceed: impl Fn(Transaction) + 'static,
) -> gtk::Button {
    let cancel = button(if draft { "Back to Edit" } else { "Cancel" }, &[]);
    let sign = button(
        if draft {
            "Continue to Signing…"
        } else {
            "Sign"
        },
        &["suggested-action"],
    );
    let header = adw::HeaderBar::builder()
        .show_start_title_buttons(false)
        .show_end_title_buttons(false)
        .build();
    header.pack_start(&cancel);
    header.pack_end(&sign);
    let toolbar = adw::ToolbarView::new();
    toolbar.add_top_bar(&header);
    let body = gtk::ScrolledWindow::builder()
        .hscrollbar_policy(gtk::PolicyType::Never)
        .vexpand(true)
        .child(&review(app, &tx))
        .build();
    toolbar.set_content(Some(&body));
    let note = hbox(10);
    note.add_css_class("demo-signature");
    note.append(&gtk::Image::from_icon_name("dialog-information-symbolic"));
    let message = if draft {
        "Check each recipient, address and amount before signing."
    } else {
        "Demo wallet. This simulates signing only. The payment will stay pending."
    };
    let text = label(message, &[]);
    text.set_wrap(true);
    note.append(&text);
    toolbar.add_bottom_bar(&note);
    let dialog = adw::Dialog::builder()
        .title(if draft {
            "Review Payment"
        } else {
            "Sign Transaction"
        })
        .content_width(600)
        .content_height(660)
        .child(&toolbar)
        .focus_widget(&cancel)
        .build();
    let closing = dialog.downgrade();
    cancel.connect_clicked(move |_| {
        if let Some(dialog) = closing.upgrade() {
            dialog.close();
        }
    });
    let closing = dialog.downgrade();
    sign.connect_clicked(move |_| {
        if let Some(dialog) = closing.upgrade() {
            dialog.close();
            proceed(tx.clone());
        }
    });
    dialog.present(Some(&app.window));
    sign
}

fn set_status(app: &Rc<App>, id: &str, status: Status) {
    app.update_portfolio(|p| {
        if let Some(tx) = p.transaction_mut(id) {
            tx.status = status;
        }
    });
}

/// Sign a pending transaction, which stays pending until it is sent
pub fn sign(app: &Rc<App>, id: &str) {
    let Some(tx) = app.portfolio().transaction(id).cloned() else {
        return;
    };
    let (weak, id) = (Rc::downgrade(app), id.to_string());
    review_dialog(app, tx, false, move |_| {
        if let Some(app) = weak.upgrade() {
            set_status(&app, &id, Status::Signed);
            app.toast(&format!("{} is signed and pending", format::short_id(&id)));
        }
    });
}

/// Send a signed transaction: it becomes unconfirmed
pub fn send_signed(app: &Rc<App>, id: &str) {
    set_status(app, id, Status::Unconfirmed);
    app.toast(&format!("Sent, txid {}", format::short_id(id)));
}

/// The prototype writes no file
pub fn export(app: &Rc<App>, id: &str) {
    app.toast(&format!(
        "The prototype writes no file: hw would save {} for the offline computer",
        format::short_id(id)
    ));
}

/// Delete a pending transaction and free its coins, with an Undo
pub fn delete(app: &Rc<App>, id: &str) {
    let short = format::short_id(id).to_string();
    let dialog = adw::AlertDialog::new(
        Some("Delete the Pending Transaction?"),
        Some(&format!(
            "Deleting {short} frees the coins it spends. A signed copy that was sent may still be confirmed."
        )),
    );
    dialog.add_responses(&[("cancel", "Cancel"), ("delete", "Delete")]);
    dialog.set_response_appearance("delete", adw::ResponseAppearance::Destructive);
    dialog.set_close_response("cancel");
    let (weak, id) = (Rc::downgrade(app), id.to_string());
    dialog.connect_response(None, move |_, answer| {
        let Some(app) = weak.upgrade() else { return };
        if answer != "delete" {
            return;
        }
        let Some(tx) = app.portfolio().transaction(&id).cloned() else {
            return;
        };
        app.update_portfolio(|p| p.transactions.retain(|t| t.id != id));
        let undo = Rc::downgrade(&app);
        app.toast_with_undo(&format!("{short} is deleted"), move || {
            if let Some(app) = undo.upgrade() {
                app.update_portfolio(|p| p.transactions.push(tx.clone()));
            }
        });
    });
    dialog.present(Some(&app.window));
}

/// Replace an unconfirmed payment with one of a higher fee rate
pub fn bump_fee(app: &Rc<App>, id: &str) {
    let Some(tx) = app.portfolio().transaction(id).cloned() else {
        return;
    };
    let rate = gtk::SpinButton::with_range((tx.fee_rate() + 1) as f64, 500.0, 1.0);
    rate.set_value((tx.fee_rate() * 2) as f64);
    let line = hbox(8);
    line.set_halign(gtk::Align::Center);
    line.append(&label("New fee rate", &[]));
    line.append(&rate);
    line.append(&markup("sat/vB", &["dim-label"]));
    let dialog = adw::AlertDialog::new(
        Some("Bump the Fee?"),
        Some(&format!(
            "{} pays {} and waits for a block. A new transaction at a higher rate replaces it, and the change pays the difference.",
            format::short_id(id),
            format::fee_rate(tx.fee_rate())
        )),
    );
    dialog.set_extra_child(Some(&line));
    dialog.add_responses(&[("cancel", "Cancel"), ("bump", "Bump Fee")]);
    dialog.set_response_appearance("bump", adw::ResponseAppearance::Suggested);
    dialog.set_close_response("cancel");
    let weak = Rc::downgrade(app);
    dialog.connect_response(None, move |_, answer| {
        if let (Some(app), "bump") = (weak.upgrade(), answer) {
            app.toast(&format!(
                "The prototype sends nothing: hw would replace it at {}",
                format::fee_rate(rate.value() as u64)
            ));
        }
    });
    dialog.present(Some(&app.window));
}
