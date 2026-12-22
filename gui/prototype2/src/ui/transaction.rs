//! A transaction in the inspector: the fields of the transaction view of
//! hw, its label and tags to edit, its entries, and the actions that fit
//! it. Also the actions themselves, and the dialog that asks for the
//! mnemonic, which signing shares with New Payment.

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

/// What hw says before it asks for the mnemonic of a payment
pub const SIGN_AND_SEND: &str = "Typing the mnemonic signs this transaction and sends it to the network. This cannot be undone.";

/// Show a transaction in the inspector, with the actions that fit it
pub fn inspect(app: &Rc<App>, id: &str) {
    let Some(tx) = app.portfolio().transaction(id).cloned() else {
        return inspect_nothing(app);
    };
    let body = vbox(0);
    body.append(&head(app, &tx));
    body.append(&inspector_part("Details", &details(app, &tx, true)));
    body.append(&inspector_part("Entries", &entries(app, &tx)));
    app.set_selected_tx(Some(id));
    let title = if tx.status.is_pending() {
        "Pending Transaction"
    } else {
        "Transaction"
    };
    app.show_details(title, &body, &action_buttons(&tx));
}

/// Say in the inspector that no transaction is selected
pub fn inspect_nothing(app: &App) {
    app.set_selected_tx(None);
    let note = label("No transaction is selected.", &["dim-label"]);
    note.add_css_class("inspector-note");
    app.show_details("Transaction", &note, &[]);
}

/// What it is for, large, then its amount, its direction and its status
fn head(app: &App, tx: &Transaction) -> gtk::Box {
    let title = app.data().title_of(app.active(), tx);
    let amount = widgets::amount(tx.amount, app.unit(), tx.network);
    amount.add_css_class("inspector-amount");
    let line = hbox(10);
    line.append(&amount);
    line.append(&label(tx.direction.word(), &["dim-label"]));
    let head = inspector_head(&title, &line);
    head.append(&status_line(tx.status));
    head
}

/// The fields of the transaction view of hw. With `editable`, the label
/// is an entry.
pub fn details(app: &Rc<App>, tx: &Transaction, editable: bool) -> gtk::Box {
    let fields = Fields::new();
    let data = app.data();
    // The confirmations are in the status line above the details
    let date = format::date_time(tx.time);
    match data.block_of(tx) {
        Some(block) => pair(&fields, ("Date", &date), ("Block", &block.to_string())),
        None => {
            fields.text("Date", &date);
        }
    }
    let (name, what) = if tx.status == Status::NotSigned {
        ("NoSigHash", "nosigHash")
    } else {
        ("Txid", "txid")
    };
    let id = widgets::mono_label(&tx.id);
    fields.with_button(name, &id, &copy_button(app, &tx.id, what));
    let fee = format::amount(tx.fee, app.unit(), tx.network);
    pair(
        &fields,
        ("Fee", &fee),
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
    drop(data);
    if editable {
        fields.widget("Label", &label_entry(app, tx));
    } else {
        fields.text("Label", tx.label.as_deref().unwrap_or("none"));
    }
    fields.widget("Tags", &tags(app, tx, editable));
    fields.widget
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

/// Ask for the mnemonic and the passphrase, hidden, under what is to be
/// signed. They are passed on and never kept: the entries are cleared when
/// the dialog closes.
pub fn ask_mnemonic(
    app: &Rc<App>,
    heading: &str,
    warning: &str,
    confirm: &str,
    shown: Option<&gtk::Widget>,
    signed: impl Fn() + 'static,
) -> adw::Dialog {
    let mnemonic = gtk::PasswordEntry::builder().show_peek_icon(true).build();
    let passphrase = gtk::PasswordEntry::builder().show_peek_icon(true).build();
    let secrets = secrets_form(warning, &mnemonic, &passphrase);
    let cancel = button("Cancel", &[]);
    let sign = button(confirm, &["suggested-action"]);
    sign.set_sensitive(false);
    let header = adw::HeaderBar::builder()
        .show_start_title_buttons(false)
        .show_end_title_buttons(false)
        .build();
    header.pack_start(&cancel);
    header.pack_end(&sign);
    let dialog = adw::Dialog::builder()
        .title(heading)
        .content_width(560)
        .content_height(if shown.is_some() { 720 } else { -1 })
        .child(&secrets_view(&header, shown, &secrets))
        .focus_widget(&mnemonic)
        .build();

    let ready = sign.downgrade();
    mnemonic.connect_changed(move |entry| {
        if let Some(sign) = ready.upgrade() {
            sign.set_sensitive(!entry.text().trim().is_empty());
        }
    });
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
        }
        signed();
    });
    dialog.connect_closed(move |_| {
        mnemonic.set_text("");
        passphrase.set_text("");
    });
    dialog.present(Some(&app.window));
    dialog
}

/// The warning, then the mnemonic and the passphrase
fn secrets_form(
    warning: &str,
    mnemonic: &gtk::PasswordEntry,
    passphrase: &gtk::PasswordEntry,
) -> gtk::Box {
    let note = hbox(10);
    note.add_css_class("warning-note");
    note.append(&widgets::mark("status-waiting"));
    let words = label(warning, &[]);
    words.set_wrap(true);
    note.append(&words);
    let secrets = Fields::new();
    secrets.widget("Mnemonic, or a share of a backup", mnemonic);
    secrets.widget("Passphrase, or nothing if the seed has none", passphrase);
    let form = vbox(14);
    form.add_css_class("dialog-form");
    form.append(&note);
    form.append(&secrets.widget);
    form
}

/// The content of the dialog. What is signed scrolls; the warning and the
/// secrets stay in view under it.
fn secrets_view(
    header: &adw::HeaderBar,
    shown: Option<&gtk::Widget>,
    secrets: &gtk::Box,
) -> adw::ToolbarView {
    let view = adw::ToolbarView::new();
    view.add_top_bar(header);
    match shown {
        Some(shown) => {
            shown.add_css_class("dialog-review");
            let scrolled = gtk::ScrolledWindow::builder()
                .hscrollbar_policy(gtk::PolicyType::Never)
                .vexpand(true)
                .child(shown)
                .build();
            view.set_content(Some(&scrolled));
            secrets.add_css_class("dialog-secrets");
            view.add_bottom_bar(secrets);
        }
        None => view.set_content(Some(secrets)),
    }
    view
}

/// The transaction as hw shows it before the mnemonic: what it is, its
/// fields, its entries
pub fn review(app: &Rc<App>, tx: &Transaction) -> gtk::Widget {
    let review = vbox(0);
    review.append(&head(app, tx));
    review.append(&inspector_part("Details", &details(app, tx, false)));
    review.append(&inspector_part("Entries", &entries(app, tx)));
    review.upcast()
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
    let shown = review(app, &tx);
    ask_mnemonic(
        app,
        "Sign the Transaction",
        "Typing the mnemonic signs this transaction. It stays pending until you send it.",
        "Sign",
        Some(&shown),
        move || {
            if let Some(app) = weak.upgrade() {
                set_status(&app, &id, Status::Signed);
                app.toast(&format!("{} is signed and pending", format::short_id(&id)));
            }
        },
    );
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
