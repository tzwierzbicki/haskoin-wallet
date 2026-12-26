//! New Payment: one form. The network to pay from, the recipients as a
//! table to fill in, with the contacts offered as one types, then the
//! label, the tag and the fee rate. The inspector shows the totals, as at
//! the bottom of an invoice, and the buttons that save or send it.

use std::cell::{Cell, RefCell};
use std::rc::{Rc, Weak};

use adw::prelude::*;

use super::widgets::{
    button, choice, form, hbox, label, markup, scrolled_page, section, spacer, vbox,
};
use super::{App, Page, View, transaction};
use crate::figures::{self, PaymentTotals};
use crate::format;
use crate::mock;
use crate::model::{Contact, Network, Unit};

/// The width of an amount: one of 8 decimals, "21.00000000", fits. Pay to
/// takes the rest, so that a bc1q address of 42 characters shows whole at
/// the default size of the window.
const AMOUNT_WIDTH: i32 = 112;
/// The room between the columns of the recipients
const GAP: i32 = 8;

/// The page New Payment, to pay from a network
pub fn page(app: &Rc<App>, network: Network) -> View {
    let form = Form::new(app, network);
    let sections = [
        form.network_choice(app),
        section("Recipients", None, &form.recipients_table()),
        section("Payment options", None, &form.details()),
    ];
    let mut view = View::new(&scrolled_page(&sections), "New Payment");
    let (shown, updated) = (form.clone(), form.clone());
    view.inspect = Box::new(move || shown.show_totals());
    view.update = Some(Box::new(move || updated.change_unit()));
    view.state = Some(form);
    view
}

/// A recipient: an address, the contact it belongs to, and an amount
struct Recipient {
    row: gtk::Box,
    address: gtk::Entry,
    contact: gtk::Label,
    amount: gtk::Entry,
    remove: gtk::Button,
    suggestions: gtk::Popover,
    offered: gtk::ListBox,
}

impl Recipient {
    /// The address and the amount in sat, once both are given
    fn payment(&self, unit: Unit) -> Option<(String, u64)> {
        let address = self.address.text().trim().to_string();
        let sat = format::parse_amount(&self.amount.text(), unit)?;
        (!address.is_empty() && sat > 0).then_some((address, sat))
    }
}

/// The form of a payment, as it is filled in
pub struct Form {
    app: Weak<App>,
    me: Weak<Form>,
    network: Network,
    /// The unit the amounts were typed in
    unit: Cell<Unit>,
    recipients: RefCell<Vec<Rc<Recipient>>>,
    rows: gtk::Box,
    amount_title: gtk::Label,
    spendable: gtk::Label,
    /// The buttons Max and Remove of each row, and the room above them in
    /// the row of titles, so that the titles stand over their columns
    buttons: gtk::SizeGroup,
    label: gtk::Entry,
    tag: gtk::DropDown,
    tag_names: Vec<String>,
    rates: adw::ToggleGroup,
    rate_note: gtk::Label,
    custom: gtk::SpinButton,
}

impl Form {
    fn new(app: &Rc<App>, network: Network) -> Rc<Form> {
        let tag_names: Vec<String> = app.data().tags.iter().map(|t| t.name.clone()).collect();
        let tag = choice("No tag", &tag_names);
        let form = Rc::new_cyclic(|me| Form {
            app: Rc::downgrade(app),
            me: me.clone(),
            network,
            unit: Cell::new(app.unit()),
            recipients: RefCell::new(Vec::new()),
            rows: vbox(0),
            amount_title: label("", &["caption-heading", "dim-label"]),
            spendable: label("", &["numeric"]),
            buttons: gtk::SizeGroup::new(gtk::SizeGroupMode::Horizontal),
            label: gtk::Entry::builder()
                .placeholder_text("What the payment is for")
                .hexpand(true)
                .build(),
            tag,
            tag_names,
            rates: adw::ToggleGroup::new(),
            rate_note: label("", &["numeric"]),
            custom: gtk::SpinButton::with_range(1.0, 1000.0, 1.0),
        });
        form.add_recipient();
        form.connect();
        form
    }

    fn app(&self) -> Rc<App> {
        self.app.upgrade().expect("the app outlives its pages")
    }

    /// Run `f` on the form from a signal, while the form is alive
    fn on(&self, f: impl Fn(&Rc<Form>) + 'static) -> impl Fn() + 'static {
        let me = self.me.clone();
        move || {
            if let Some(form) = me.upgrade() {
                f(&form);
            }
        }
    }

    fn connect(&self) {
        let totals = self.on(|form| form.show_totals());
        self.rates.connect_active_notify(move |_| totals());
        let totals = self.on(|form| form.show_totals());
        self.custom.connect_value_notify(move |_| totals());
    }

    /// The networks of the portfolio, and what is spendable on this one
    fn network_choice(&self, app: &Rc<App>) -> gtk::Widget {
        let choice = adw::ToggleGroup::new();
        for &network in &app.portfolio().networks {
            choice.add(
                adw::Toggle::builder()
                    .name(network.name())
                    .label(network.chain())
                    .build(),
            );
        }
        choice.set_active_name(Some(self.network.name()));
        let weak = Rc::downgrade(app);
        choice.connect_active_name_notify(move |choice| {
            let network = Network::ALL
                .into_iter()
                .find(|n| choice.active_name().as_deref() == Some(n.name()));
            if let (Some(app), Some(network)) = (weak.upgrade(), network) {
                app.show(Page::Payment(network));
            }
        });
        let line = hbox(12);
        if app.portfolio().networks.len() > 1 {
            line.append(&choice);
        } else {
            line.append(&label(self.network.chain(), &["heading"]));
        }
        line.append(&spacer());
        let funds = vbox(3);
        let name = label("Spendable", &["caption", "dim-label"]);
        name.set_xalign(1.0);
        self.spendable.set_xalign(1.0);
        funds.append(&name);
        funds.append(&self.spendable);
        line.append(&funds);
        section("Pay from", None, &line)
    }

    /// The table of recipients, and a button to add one
    fn recipients_table(&self) -> gtk::Box {
        let titles = hbox(GAP);
        titles.add_css_class("form-table-titles");
        let pay_to = label("Address or contact", &["caption-heading", "dim-label"]);
        pay_to.set_hexpand(true);
        titles.append(&pay_to);
        self.amount_title.set_width_request(AMOUNT_WIDTH);
        self.amount_title.set_xalign(1.0);
        titles.append(&self.amount_title);
        // The room of the buttons Max and Remove
        let room = hbox(0);
        self.buttons.add_widget(&room);
        titles.append(&room);
        self.show_amount_title();
        let add = gtk::Button::builder()
            .child(
                &adw::ButtonContent::builder()
                    .icon_name("list-add-symbolic")
                    .label("Add Recipient")
                    .build(),
            )
            .halign(gtk::Align::Start)
            .build();
        add.add_css_class("flat");
        add.add_css_class("add-row");
        let more = self.on(|form| {
            form.add_recipient().address.grab_focus();
        });
        add.connect_clicked(move |_| more());
        let table = vbox(0);
        table.add_css_class("form-table");
        table.append(&titles);
        table.append(&self.rows);
        table.append(&add);
        table
    }

    fn show_amount_title(&self) {
        let unit = format::unit_name(self.unit.get(), self.network);
        self.amount_title.set_text(&format!("Amount, {unit}"));
    }

    /// The label, the tag and the fee rate, as fields of a form
    fn details(&self) -> gtk::Grid {
        let rates = mock::fee_rates(self.network);
        for (name, rate) in [("low", rates[0]), ("median", rates[1]), ("high", rates[2])] {
            let title = format!("{}{}", name[..1].to_uppercase(), &name[1..]);
            self.rates.add(
                adw::Toggle::builder()
                    .name(name)
                    .label(title)
                    .tooltip(format::fee_rate(rate))
                    .build(),
            );
        }
        self.rates.add(
            adw::Toggle::builder()
                .name("custom")
                .label("Custom")
                .build(),
        );
        self.rates.set_active_name(Some("median"));
        self.custom.set_value(rates[1] as f64);
        self.custom.set_visible(false);
        self.rates.set_halign(gtk::Align::Start);
        let custom = hbox(8);
        custom.append(&self.custom);
        custom.append(&label("sat/vB", &["dim-label"]));
        self.custom
            .bind_property("visible", &custom, "visible")
            .sync_create()
            .build();
        let fee = vbox(8);
        fee.append(&self.rates);
        fee.append(&self.rate_note);
        fee.append(&custom);
        self.tag.set_halign(gtk::Align::Start);
        form(&[
            ("Label", self.label.clone().upcast()),
            ("Tag", self.tag.clone().upcast()),
            ("Fee rate", fee.upcast()),
        ])
    }

    /// The rate chosen, in sat/vB
    fn rate(&self) -> u64 {
        let rates = mock::fee_rates(self.network);
        match self.rates.active_name().as_deref() {
            Some("low") => rates[0],
            Some("high") => rates[2],
            Some("custom") => self.custom.value() as u64,
            _ => rates[1],
        }
    }

    fn add_recipient(&self) -> Rc<Recipient> {
        let recipient = self.recipient();
        self.rows.append(&recipient.row);
        self.recipients.borrow_mut().push(recipient.clone());
        self.update_remove_buttons();
        self.show_totals();
        recipient
    }

    fn remove_recipient(&self, row: &gtk::Box) {
        if self.recipients.borrow().len() < 2 {
            return;
        }
        self.recipients.borrow_mut().retain(|r| &r.row != row);
        self.rows.remove(row);
        self.update_remove_buttons();
        self.show_totals();
    }

    /// Keep a recipient row available while the form is open.
    fn update_remove_buttons(&self) {
        let recipients = self.recipients.borrow();
        for recipient in recipients.iter() {
            recipient.remove.set_sensitive(recipients.len() > 1);
        }
    }

    fn recipient(&self) -> Rc<Recipient> {
        let address = gtk::Entry::builder()
            .placeholder_text("An address, or the name of a contact")
            .hexpand(true)
            .build();
        address.add_css_class("monospace");
        let contact = label("", &["caption", "dim-label"]);
        contact.set_visible(false);
        // A long contact name must not determine the width of the entry.
        contact.set_max_width_chars(1);
        contact.set_ellipsize(gtk::pango::EllipsizeMode::End);
        let amount = gtk::Entry::builder()
            .input_purpose(gtk::InputPurpose::Number)
            .xalign(1.0)
            .width_chars(1)
            .max_width_chars(1)
            .width_request(AMOUNT_WIDTH)
            .build();
        amount.add_css_class("numeric");
        amount.set_valign(gtk::Align::Start);
        let max = button("Max", &["flat"]);
        max.set_tooltip_text(Some("All the spendable coins, less the fee"));
        let remove = gtk::Button::from_icon_name("user-trash-symbolic");
        remove.add_css_class("flat");
        remove.set_tooltip_text(Some("Remove recipient"));
        let buttons = hbox(GAP);
        buttons.set_valign(gtk::Align::Start);
        buttons.append(&max);
        buttons.append(&remove);
        self.buttons.add_widget(&buttons);
        let row = hbox(GAP);
        row.add_css_class("form-table-row");
        let pay_to = vbox(4);
        pay_to.set_hexpand(true);
        pay_to.append(&address);
        pay_to.append(&contact);
        row.append(&pay_to);
        row.append(&amount);
        row.append(&buttons);
        let offered = gtk::ListBox::new();
        offered.add_css_class("suggestions");
        let suggestions = gtk::Popover::builder()
            .child(&offered)
            .autohide(false)
            .has_arrow(false)
            .position(gtk::PositionType::Bottom)
            .halign(gtk::Align::Start)
            .build();
        suggestions.set_parent(&address);
        let popover = suggestions.clone();
        address.connect_destroy(move |_| popover.unparent());
        let recipient = Rc::new(Recipient {
            row,
            address,
            contact,
            amount,
            remove: remove.clone(),
            suggestions,
            offered,
        });
        self.connect_recipient(&recipient, &max, &remove);
        recipient
    }

    fn connect_recipient(
        &self,
        recipient: &Rc<Recipient>,
        max: &gtk::Button,
        remove: &gtk::Button,
    ) {
        let weak = Rc::downgrade(recipient);
        let typed = self.on(move |form| {
            if let Some(recipient) = weak.upgrade() {
                form.suggest(&recipient);
                form.name_contact(&recipient);
            }
            form.show_totals();
        });
        recipient.address.connect_changed(move |_| typed());
        let totals = self.on(|form| form.show_totals());
        recipient.amount.connect_changed(move |_| totals());
        let weak = Rc::downgrade(recipient);
        let fill = self.on(move |form| {
            if let Some(recipient) = weak.upgrade() {
                form.fill_max(&recipient);
            }
        });
        max.connect_clicked(move |_| fill());
        let row = recipient.row.downgrade();
        let gone = self.on(move |form| {
            if let Some(row) = row.upgrade() {
                form.remove_recipient(&row);
            }
        });
        remove.connect_clicked(move |_| gone());
        let weak = Rc::downgrade(recipient);
        let picked = self.on(move |form| {
            if let Some(recipient) = weak.upgrade() {
                form.pick(&recipient);
            }
        });
        recipient
            .offered
            .connect_row_activated(move |_, _| picked());
    }

    /// Offer the contacts whose name or address starts with what is typed
    fn suggest(&self, recipient: &Recipient) {
        let app = self.app();
        let data = app.data();
        let typed = recipient.address.text();
        let matching: Vec<Contact> = if data.contact_at(typed.trim()).is_some() {
            Vec::new()
        } else {
            data.contacts_matching(self.network, &typed)
                .into_iter()
                .cloned()
                .collect()
        };
        while let Some(row) = recipient.offered.first_child() {
            recipient.offered.remove(&row);
        }
        for contact in &matching {
            recipient.offered.append(&suggestion(contact));
        }
        recipient.suggestions.set_visible(!matching.is_empty());
    }

    /// Pay the contact first offered: its address, and its tag for the
    /// payment
    fn pick(&self, recipient: &Recipient) {
        let chosen = recipient
            .offered
            .selected_row()
            .or_else(|| recipient.offered.row_at_index(0))
            .map(|row| row.widget_name().to_string());
        let Some(address) = chosen else { return };
        recipient.suggestions.popdown();
        recipient.address.set_text(&address);
        self.tag_of_contact(&address);
        recipient.amount.grab_focus();
    }

    /// Name the contact of the address typed, if it is one
    fn name_contact(&self, recipient: &Recipient) {
        let app = self.app();
        let name = app
            .data()
            .contact_at(recipient.address.text().trim())
            .map(|c| c.name.clone());
        recipient.contact.set_text(name.as_deref().unwrap_or(""));
        recipient.contact.set_tooltip_text(name.as_deref());
        recipient.contact.set_visible(name.is_some());
    }

    /// The spendable coins, less the fee and what the others get
    fn fill_max(&self, recipient: &Recipient) {
        let app = self.app();
        let unit = self.unit.get();
        let others: Vec<u64> = self
            .recipients
            .borrow()
            .iter()
            .filter(|r| !std::ptr::eq(r.as_ref(), recipient))
            .filter_map(|r| r.payment(unit).map(|p| p.1))
            .collect();
        let spendable = figures::balance(&app.portfolio(), self.network).spendable;
        let max = figures::max_amount(self.network, &others, self.rate(), spendable);
        recipient.amount.set_text(&format::typed_amount(max, unit));
    }

    fn payments(&self) -> Vec<(String, u64)> {
        let unit = self.unit.get();
        self.recipients
            .borrow()
            .iter()
            .filter_map(|r| r.payment(unit))
            .collect()
    }

    fn totals(&self) -> PaymentTotals {
        let app = self.app();
        let amounts: Vec<u64> = self.payments().into_iter().map(|p| p.1).collect();
        let holdings = figures::balance(&app.portfolio(), self.network);
        figures::payment_totals(self.network, &amounts, self.rate(), holdings)
    }

    /// The amounts typed in the unit before, shown in the unit now
    fn change_unit(&self) {
        let (before, now) = (self.unit.get(), self.app().unit());
        for recipient in self.recipients.borrow().iter() {
            if let Some(sat) = format::parse_amount(&recipient.amount.text(), before) {
                recipient.amount.set_text(&format::typed_amount(sat, now));
            }
        }
        self.unit.set(now);
        self.show_amount_title();
        self.show_totals();
    }

    /// The totals in the inspector, and the buttons to save or send
    fn show_totals(&self) {
        let Some(app) = self.app.upgrade() else {
            return;
        };
        let custom = self.rates.active_name().as_deref() == Some("custom");
        self.custom.set_visible(custom);
        self.rate_note.set_visible(!custom);
        self.rate_note.set_text(&format::fee_rate(self.rate()));
        let spendable = figures::balance(&app.portfolio(), self.network).spendable;
        self.spendable
            .set_text(&format::amount(spendable, self.unit.get(), self.network));
        let totals = self.totals();
        let complete = self.payments().len() == self.recipients.borrow().len();
        let ready = complete && totals.balance_after.is_some();
        let save = button("Save Unsigned…", &[]);
        save.set_sensitive(ready);
        save.set_tooltip_text(Some("Prepare it for an offline computer that signs"));
        let send = button("Sign and Send…", &["suggested-action"]);
        send.set_sensitive(ready);
        let ask = self.on(|form| form.sign_and_send());
        send.connect_clicked(move |_| ask());
        let weak = Rc::downgrade(&app);
        save.connect_clicked(move |_| {
            if let Some(app) = weak.upgrade() {
                app.toast("The prototype writes no file: hw would prepare the payment, not signed");
            }
        });
        app.set_selected_tx(None);
        app.show_details(
            "Totals",
            &self.invoice(&app, totals, complete),
            &[save, send],
        );
    }

    /// The totals as at the bottom of an invoice
    fn invoice(&self, app: &App, totals: PaymentTotals, complete: bool) -> gtk::Box {
        let unit = app.unit();
        let total = if complete {
            "Total payment"
        } else {
            "Estimated total"
        };
        let total_amount = super::widgets::amount(totals.total, unit, self.network);
        total_amount.add_css_class("figure");
        total_amount.add_css_class("payment-total");
        let summary = super::widgets::inspector_head(total, &total_amount);
        let grid = gtk::Grid::builder()
            .column_spacing(12)
            .row_spacing(10)
            .build();
        grid.add_css_class("invoice");
        let figure = |sat: u64| {
            let value = markup(&format::figure_markup(sat, unit), &["numeric"]);
            value.set_xalign(1.0);
            value.set_hexpand(true);
            value
        };
        let line = |row: i32, name: &str, detail: Option<String>, value: gtk::Label| {
            let names = vbox(2);
            names.append(&label(name, &[]));
            if let Some(detail) = detail {
                names.append(&label(&detail, &["caption", "dim-label", "numeric"]));
            }
            value.set_valign(gtk::Align::Start);
            grid.attach(&names, 0, row, 1, 1);
            grid.attach(&value, 1, row, 1, 1);
        };
        let count = self.payments().len();
        line(
            0,
            "Recipient subtotal",
            Some(format::plural(count as i64, "recipient")),
            figure(totals.recipients),
        );
        let rate = format!("{} × {} vB", format::fee_rate(totals.rate), totals.size);
        line(1, "Estimated fee", Some(rate), figure(totals.fee));
        match totals.balance_after {
            Some(after) => line(2, "Balance after", None, figure(after)),
            None => {
                let spendable = figures::balance(&app.portfolio(), self.network).spendable;
                let over = label(
                    &format!(
                        "This payment exceeds the {} spendable.",
                        format::amount(spendable, unit, self.network)
                    ),
                    &["waiting"],
                );
                over.set_wrap(true);
                grid.attach(&over, 0, 2, 2, 1);
            }
        }
        let body = vbox(0);
        body.append(&summary);
        body.append(&super::widgets::inspector_part("Breakdown", &grid));
        if !complete {
            let note = label(
                "Enter an address and an amount for each recipient.",
                &["inspector-note", "dim-label"],
            );
            note.set_wrap(true);
            body.append(&note);
        }
        body
    }

    fn tags(&self) -> Vec<String> {
        (self.tag.selected() as usize)
            .checked_sub(1)
            .and_then(|i| self.tag_names.get(i))
            .cloned()
            .into_iter()
            .collect()
    }

    /// Fill the form as a user would, for the screenshot tour: the
    /// landlord picked among the contacts offered, and a second recipient
    pub fn fill_example(&self) {
        let first = self.recipients.borrow()[0].clone();
        first.address.set_text("land");
        self.pick(&first);
        first.amount.set_text("0.006");
        let second = self.add_recipient();
        second
            .address
            .set_text("bc1qar0srrr7xfkvy5l643lydnw9re59gtzzwf5mdq");
        second.amount.set_text("0.00085");
        self.label.set_text("rent of January, and the plumber");
    }

    /// Pay a contact: its address in the first recipient, its tag for the
    /// payment
    pub fn pay_to(&self, address: &str) {
        let first = self.recipients.borrow()[0].clone();
        first.address.set_text(address);
        first.suggestions.popdown();
        self.tag_of_contact(address);
        first.amount.grab_focus();
    }

    /// Take the first tag of the contact of an address for the payment
    fn tag_of_contact(&self, address: &str) {
        let app = self.app();
        let tag = app
            .data()
            .contact_at(address)
            .and_then(|c| c.tags.first().cloned());
        if let Some(index) = tag.and_then(|tag| self.tag_names.iter().position(|t| *t == tag)) {
            self.tag.set_selected(index as u32 + 1);
        }
    }

    /// Start a recipient as a user would, for the screenshot tour: the
    /// contacts whose name starts with "a" are offered
    pub fn suggest_example(&self) -> gtk::Popover {
        let last = self.add_recipient();
        last.address.set_text("a");
        last.suggestions.clone()
    }

    /// Ask for the mnemonic under the payment as hw shows it, then send it
    pub fn sign_and_send(&self) {
        let app = self.app();
        let note = self.label.text().trim().to_string();
        let tx = mock::prepared(
            self.network,
            &self.payments(),
            self.rate(),
            (!note.is_empty()).then_some(note),
            self.tags(),
        );
        let shown = transaction::review(&app, &tx);
        let weak = Rc::downgrade(&app);
        transaction::ask_mnemonic(
            &app,
            "Sign and Send",
            transaction::SIGN_AND_SEND,
            "Sign and Send",
            Some(&shown),
            move || {
                if let Some(app) = weak.upgrade() {
                    sent(&app, tx.clone());
                }
            },
        );
    }
}

/// The payment is sent: it joins the ledger, which shows it
fn sent(app: &Rc<App>, tx: crate::model::Transaction) {
    let tx = mock::sent(tx);
    let (id, network) = (tx.id.clone(), tx.network);
    app.update_portfolio(|p| {
        p.transactions.retain(|t| t.id != tx.id);
        p.transactions.push(tx);
    });
    app.ledger.borrow_mut().tab = super::network::Tab::Transactions;
    app.show(Page::Network(network));
    app.select(&format!("tx:{id}"));
    app.toast(&format!("Sent, txid {}", format::short_id(&id)));
}

/// A contact offered for a recipient: its name and its address; the row
/// is named by the address
fn suggestion(contact: &Contact) -> gtk::ListBoxRow {
    let line = hbox(12);
    line.append(&label(&contact.name, &[]));
    line.append(&label(
        &format::cut_address(&contact.address),
        &["monospace", "dim-label"],
    ));
    let row = gtk::ListBoxRow::builder().child(&line).build();
    row.set_widget_name(&contact.address);
    row
}
