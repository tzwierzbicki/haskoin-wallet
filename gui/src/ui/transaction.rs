//! The details of a transaction: the fields of the transaction view of
//! hw, the label and the tags to edit, and the actions that fit it. Also
//! the dialog that asks for the mnemonic, which signing shares with Send.

use std::rc::Rc;

use adw::prelude::*;

use super::App;
use super::widgets::{
    self, Sign, amount, button, column, copy_button, direction_badge, group, hbox, label, property,
    tag_pills, vbox,
};
use crate::format;
use crate::model::{Direction, Line, Status, Transaction};

pub fn page(app: &Rc<App>, id: &str) -> Option<adw::NavigationPage> {
    let tx = app.portfolio().transaction(id)?.clone();
    let column = column();
    column.append(&summary(app, &tx));
    if let Some(actions) = actions(app, &tx) {
        column.append(&actions);
    }
    for group in view(app, &tx, true) {
        column.append(&group);
    }
    let title = format!("Transaction {}", format::short_id(&tx.id));
    Some(widgets::page(&title, &column).page)
}

/// The head of the details: the direction, what the transaction is for,
/// its amount and its status
pub fn summary(app: &Rc<App>, tx: &Transaction) -> gtk::Box {
    let title = app.data().title_of(tx);
    let badge = direction_badge(tx);
    badge.add_css_class("large");
    badge.set_halign(gtk::Align::Center);
    let figure = amount(app, tx.amount, tx.network, Sign::Of(tx.direction));
    figure.add_css_class("detail-amount");
    figure.set_xalign(0.5);
    let direction = match tx.direction {
        Direction::Incoming => "Incoming",
        Direction::Outgoing => "Outgoing",
    };
    let status = format!(
        "{direction} · {} · {}",
        format::status(tx.status),
        format::fee_rate(tx.fee_rate())
    );
    let head = vbox(6);
    head.add_css_class("summary");
    head.append(&badge);
    let name = label(&title, &["title-2"]);
    name.set_xalign(0.5);
    name.set_wrap(true);
    head.append(&name);
    head.append(&figure);
    let status = label(&status, &["dim-label"]);
    status.set_xalign(0.5);
    head.append(&status);
    head
}

/// The buttons of what can be done with the transaction now
fn actions(app: &Rc<App>, tx: &Transaction) -> Option<gtk::Box> {
    let row = hbox(10);
    row.set_halign(gtk::Align::Center);
    let add = |text: &str, classes: &[&str], run: fn(&Rc<App>, &str)| {
        let action = button(text, classes);
        action.add_css_class("pill");
        let (weak, id) = (Rc::downgrade(app), tx.id.clone());
        action.connect_clicked(move |_| {
            if let Some(app) = weak.upgrade() {
                run(&app, &id);
            }
        });
        row.append(&action);
    };
    match (tx.status, tx.direction) {
        (Status::NotSigned, _) => {
            add("Sign…", &["suggested-action"], sign);
            add("Export…", &[], export);
            add("Delete…", &["destructive-action"], delete);
        }
        (Status::Signed, _) => {
            add("Send", &["suggested-action"], send_signed);
            add("Export…", &[], export);
            add("Delete…", &["destructive-action"], delete);
        }
        (Status::Unconfirmed, Direction::Outgoing) => {
            add("Bump the Fee…", &["suggested-action"], bump_fee)
        }
        _ => return None,
    }
    Some(row)
}

/// The fields of the transaction view of hw, in its order. With
/// `editable`, the label and the tags can change.
pub fn view(app: &Rc<App>, tx: &Transaction, editable: bool) -> Vec<adw::PreferencesGroup> {
    let fields = group("Transaction");
    let (portfolio, network) = (app.portfolio().name.clone(), tx.network);
    fields.add(&property("Portfolio", &portfolio));
    fields.add(&property("Network", network.name()));
    let kinds: Vec<&str> = tx.kinds.iter().map(|k| k.name()).collect();
    fields.add(&property("Types", &kinds.join(", ")));
    fields.add(&label_row(app, tx, editable));
    fields.add(&tags_row(app, tx, editable));
    let (id_name, id_what) = if tx.status == Status::NotSigned {
        ("NoSigHash", "nosigHash")
    } else {
        ("Txid", "txid")
    };
    let id = property(id_name, &tx.id);
    id.add_css_class("monospace-value");
    id.add_suffix(&copy_button(app, &tx.id, id_what));
    fields.add(&id);
    fields.add(&property("Short id", format::short_id(&tx.id)));
    fields.add(&property("Created", &format::date_time(tx.time)));
    let fee = property("Fee", &format::fee_rate(tx.fee_rate()));
    fee.add_suffix(&amount(app, tx.fee, network, Sign::None));
    fields.add(&fee);
    let lock = if tx.lock_time == 0 {
        "none".to_string()
    } else {
        format!("block {}", tx.lock_time)
    };
    fields.add(&property("Lock time", &lock));

    let mut groups = vec![fields];
    for (title, lines) in [("To", &tx.to), ("Change", &tx.change), ("From", &tx.from)] {
        if !lines.is_empty() {
            let group = group(title);
            for line in lines {
                group.add(&line_row(app, tx, line));
            }
            groups.push(group);
        }
    }
    groups
}

fn label_row(app: &Rc<App>, tx: &Transaction, editable: bool) -> gtk::Widget {
    let text = tx.label.clone().unwrap_or_default();
    if !editable {
        return property(
            "Label",
            &if text.is_empty() {
                "none".into()
            } else {
                format!("“{text}”")
            },
        )
        .upcast();
    }
    let row = adw::EntryRow::builder()
        .title("Label")
        .text(&text)
        .show_apply_button(true)
        .build();
    let (weak, id) = (Rc::downgrade(app), tx.id.clone());
    row.connect_apply(move |row| {
        let Some(app) = weak.upgrade() else { return };
        let label = row.text().trim().to_string();
        app.update_portfolio(|p| {
            if let Some(tx) = p.transactions.iter_mut().find(|tx| tx.id == id) {
                tx.label = (!label.is_empty()).then_some(label);
            }
        });
        app.toast("The label is saved");
    });
    row.upcast()
}

/// The tags of the transaction, and a menu to add one
fn tags_row(app: &Rc<App>, tx: &Transaction, editable: bool) -> adw::ActionRow {
    let row = property("Tags", if tx.tags.is_empty() { "none" } else { "" });
    if !tx.tags.is_empty() {
        row.add_suffix(&tag_pills(app, &tx.tags));
    }
    if editable {
        row.add_suffix(&add_tag_button(app, tx, &row));
    }
    row
}

fn add_tag_button(app: &Rc<App>, tx: &Transaction, row: &adw::ActionRow) -> gtk::MenuButton {
    let choices = vbox(2);
    let menu = gtk::MenuButton::builder()
        .icon_name("list-add-symbolic")
        .tooltip_text("Add a Tag")
        .valign(gtk::Align::Center)
        .build();
    menu.add_css_class("flat");
    let names: Vec<String> = app
        .data()
        .tags
        .iter()
        .map(|t| t.name.clone())
        .filter(|t| !tx.tags.contains(t))
        .collect();
    for name in names {
        let choice = gtk::Button::builder()
            .child(&widgets::tag_pill(app, &name))
            .build();
        choice.add_css_class("flat");
        let (weak, id, menu_weak, row) = (
            Rc::downgrade(app),
            tx.id.clone(),
            menu.downgrade(),
            row.downgrade(),
        );
        choice.connect_clicked(move |_| {
            let (Some(app), Some(menu), Some(row)) =
                (weak.upgrade(), menu_weak.upgrade(), row.upgrade())
            else {
                return;
            };
            menu.popdown();
            app.update_portfolio(|p| {
                if let Some(tx) = p.transactions.iter_mut().find(|tx| tx.id == id) {
                    tx.tags.push(name.clone());
                }
            });
            row.set_subtitle("");
            row.add_suffix(&widgets::tag_pill(&app, &name));
            menu.set_visible(false);
            app.toast(&format!("The transaction is tagged {name}"));
        });
        choices.append(&choice);
    }
    menu.set_popover(Some(&gtk::Popover::builder().child(&choices).build()));
    menu
}

/// An output or an input: the address, whose it is, and the amount
fn line_row(app: &Rc<App>, tx: &Transaction, line: &Line) -> adw::ActionRow {
    let whose = match (&line.path, app.data().contact_at(&line.address)) {
        (Some(path), _) => path.clone(),
        (None, Some(contact)) => format!("contact “{}”", contact.name),
        (None, None) => "not of this portfolio".into(),
    };
    let row = adw::ActionRow::builder()
        .title(&line.address)
        .subtitle(&whose)
        .use_markup(false)
        .title_selectable(true)
        .build();
    row.add_css_class("address-row");
    row.add_suffix(&amount(app, line.amount, tx.network, Sign::None));
    row
}

/// Ask for the mnemonic and the passphrase, hidden. They are passed on and
/// never kept: the entries are cleared when the dialog closes.
pub fn ask_mnemonic(
    app: &Rc<App>,
    heading: &str,
    warning: &str,
    confirm: &str,
    signed: impl Fn() + 'static,
) {
    let mnemonic = adw::PasswordEntryRow::builder()
        .title("Mnemonic, or a share of a backup")
        .build();
    let passphrase = adw::PasswordEntryRow::builder()
        .title("Passphrase, or nothing if the seed has none")
        .build();
    let secrets = group("");
    secrets.add(&mnemonic);
    secrets.add(&passphrase);
    let words = label(warning, &[]);
    words.set_wrap(true);
    let note = hbox(12);
    note.set_css_classes(&["card", "warning-card"]);
    note.append(&gtk::Image::from_icon_name("dialog-warning-symbolic"));
    note.append(&words);
    let content = vbox(18);
    content.set_css_classes(&["dialog-content"]);
    content.append(&note);
    content.append(&secrets);

    let cancel = button("Cancel", &[]);
    let sign = button(confirm, &["suggested-action"]);
    sign.set_sensitive(false);
    let header = adw::HeaderBar::builder()
        .show_start_title_buttons(false)
        .show_end_title_buttons(false)
        .build();
    header.pack_start(&cancel);
    header.pack_end(&sign);
    let view = adw::ToolbarView::new();
    view.add_top_bar(&header);
    view.set_content(Some(&content));
    let dialog = adw::Dialog::builder()
        .title(heading)
        .content_width(520)
        .child(&view)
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
}

fn set_status(app: &App, id: &str, status: Status) {
    app.update_portfolio(|p| {
        if let Some(tx) = p.transactions.iter_mut().find(|tx| tx.id == id) {
            tx.status = status;
        }
    });
}

/// Sign a pending transaction, which stays pending until it is sent
pub fn sign(app: &Rc<App>, id: &str) {
    let (weak, id) = (Rc::downgrade(app), id.to_string());
    ask_mnemonic(
        app,
        "Sign the Transaction",
        "Typing the mnemonic signs this transaction. It stays pending until you send it.",
        "Sign",
        move || {
            if let Some(app) = weak.upgrade() {
                set_status(&app, &id, Status::Signed);
                app.toast(&format!("{} is signed and pending", format::short_id(&id)));
                app.reload();
            }
        },
    );
}

pub fn send_signed(app: &Rc<App>, id: &str) {
    set_status(app, id, Status::Unconfirmed);
    app.toast(&format!("Sent, txid {}", format::short_id(id)));
    app.reload();
}

/// The prototype writes no file
pub fn export(app: &Rc<App>, id: &str) {
    app.toast(&format!(
        "The prototype writes no file: hw would save {} for the offline computer",
        format::short_id(id)
    ));
}

/// Delete a pending transaction and free its coins, with an Undo
fn delete(app: &Rc<App>, id: &str) {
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
        app.reload();
        let undo = Rc::downgrade(&app);
        app.toast_with_undo(&format!("{short} is deleted"), move || {
            if let Some(app) = undo.upgrade() {
                app.update_portfolio(|p| p.transactions.push(tx.clone()));
                app.reload();
            }
        });
    });
    dialog.present(Some(&app.window));
}

/// Replace an unconfirmed payment with one of a higher fee rate
fn bump_fee(app: &Rc<App>, id: &str) {
    let Some(tx) = app.portfolio().transaction(id).cloned() else {
        return;
    };
    let rate = adw::SpinRow::with_range((tx.fee_rate() + 1) as f64, 500.0, 1.0);
    rate.set_title("New fee rate, in sat/vB");
    rate.set_value((tx.fee_rate() * 2) as f64);
    let rows = gtk::ListBox::new();
    rows.add_css_class("boxed-list");
    rows.set_selection_mode(gtk::SelectionMode::None);
    rows.append(&rate);
    let dialog = adw::AlertDialog::new(
        Some("Bump the Fee"),
        Some(&format!(
            "{} pays {} and waits for a block. A new transaction at a higher rate replaces it, and the change pays the difference.",
            format::short_id(id),
            format::fee_rate(tx.fee_rate())
        )),
    );
    dialog.set_extra_child(Some(&rows));
    dialog.add_responses(&[("cancel", "Cancel"), ("bump", "Bump the Fee")]);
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
