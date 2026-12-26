//! New Payment keeps the draft and its running estimate in view together.
//! A separate review shows the transaction that will be signed.

use std::cell::{Cell, RefCell};
use std::rc::{Rc, Weak};

use adw::prelude::*;

use super::widgets::{button, choice, hbox, label, scrolled_page, spacer, vbox};
use super::{App, Page, View, transaction};
use crate::figures::{self, PaymentTotals};
use crate::format;
use crate::mock;
use crate::model::{Contact, Network, Transaction, Unit};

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
        payment_section("Recipients", &form.recipients_table()).upcast(),
        payment_section("Network fee", &form.fee_options()).upcast(),
        payment_section("Payment details", &form.details()).upcast(),
    ];
    let scrolled = scrolled_page(&sections);
    scrolled.add_css_class("payment-page");
    let mut view = View::new(&scrolled, "New Payment");
    let (shown, updated) = (form.clone(), form.clone());
    view.inspect = Box::new(move || shown.show_summary());
    view.update = Some(Box::new(move || updated.change_unit()));
    view.state = Some(form);
    view
}

/// A payment section has its own surface to distinguish it from the form around it.
fn payment_section(title: &str, content: &impl IsA<gtk::Widget>) -> gtk::Box {
    let section = vbox(10);
    section.add_css_class("payment-section");
    let heading = label(title, &["heading", "payment-section-title"]);
    section.append(&heading);
    section.append(content);
    section
}

/// Put a field caption directly above its control.
fn payment_field(title: &str, control: &impl IsA<gtk::Widget>) -> gtk::Box {
    let field = vbox(5);
    let name = label(title, &["payment-field-title"]);
    name.set_mnemonic_widget(Some(control));
    field.append(&name);
    field.append(control);
    field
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
    summary: Summary,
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
            rows: vbox(6),
            amount_title: label("", &["payment-field-title"]),
            spendable: label("", &["numeric", "payment-spendable"]),
            buttons: gtk::SizeGroup::new(gtk::SizeGroupMode::Horizontal),
            label: gtk::Entry::builder()
                .placeholder_text("What the payment is for")
                .width_chars(1)
                .max_width_chars(1)
                .hexpand(true)
                .build(),
            tag,
            tag_names,
            rates: adw::ToggleGroup::new(),
            summary: Summary::new(),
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
        let totals = self.on(|form| form.update_summary());
        self.rates.connect_active_notify(move |_| totals());
        let totals = self.on(|form| form.update_summary());
        self.custom.connect_value_notify(move |_| totals());

        let review = self.on(|form| {
            form.review_payment();
        });
        self.summary.review.connect_clicked(move |_| review());
        let save = self.on(|form| {
            form.app()
                .toast("This prototype does not write transaction files");
        });
        self.summary.save.connect_clicked(move |_| save());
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
        let source = vbox(5);
        let portfolio = label(&app.portfolio().name, &["heading", "payment-portfolio"]);
        portfolio.set_ellipsize(gtk::pango::EllipsizeMode::End);
        source.append(&portfolio);
        if app.portfolio().networks.len() > 1 {
            choice.set_halign(gtk::Align::Start);
            choice.add_css_class("payment-network");
            source.append(&choice);
        } else {
            source.append(&label(self.network.chain(), &["dim-label"]));
        }
        line.append(&source);
        line.append(&spacer());
        let funds = vbox(4);
        funds.set_valign(gtk::Align::Center);
        let name = label("Spendable on this network", &["payment-field-title"]);
        name.set_xalign(1.0);
        self.spendable.set_xalign(1.0);
        funds.append(&name);
        funds.append(&self.spendable);
        line.append(&funds);
        let section = payment_section("Pay from", &line);
        section.add_css_class("payment-source");
        section.upcast()
    }

    /// The table of recipients, and a button to add one
    fn recipients_table(&self) -> gtk::Box {
        let titles = hbox(GAP);
        titles.add_css_class("payment-recipient-titles");
        let pay_to = label("Address or contact", &["payment-field-title"]);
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
        add.add_css_class("payment-add-recipient");
        let more = self.on(|form| {
            form.add_recipient().address.grab_focus();
        });
        add.connect_clicked(move |_| more());
        let table = vbox(6);
        table.append(&titles);
        table.append(&self.rows);
        table.append(&add);
        table
    }

    fn show_amount_title(&self) {
        let unit = format::unit_name(self.unit.get(), self.network);
        self.amount_title.set_text(&format!("Amount ({unit})"));
    }

    /// The fee choices show their rates alongside the name of each option.
    fn fee_options(&self) -> gtk::Box {
        let rates = mock::fee_rates(self.network);
        for (name, title, rate) in [
            ("low", "Low", Some(rates[0])),
            ("median", "Standard", Some(rates[1])),
            ("high", "High", Some(rates[2])),
            ("custom", "Custom", None),
        ] {
            let option = vbox(3);
            option.add_css_class("payment-fee-option");
            option.append(&label(title, &["heading"]));
            let detail = rate
                .map(format::fee_rate)
                .unwrap_or_else(|| "Set a rate".into());
            option.append(&label(&detail, &["caption", "payment-fee-rate"]));
            self.rates.add(
                adw::Toggle::builder()
                    .name(name)
                    .child(&option)
                    .tooltip(format!("{title} · {detail}"))
                    .build(),
            );
        }
        self.rates.set_active_name(Some("median"));
        self.custom.set_value(rates[1] as f64);
        self.rates.set_homogeneous(true);
        self.rates.add_css_class("payment-fee-rates");
        let custom = hbox(8);
        custom.append(&label("Custom rate", &["payment-field-title"]));
        custom.append(&self.custom);
        custom.append(&label("sat/vB", &["dim-label"]));
        self.custom
            .bind_property("visible", &custom, "visible")
            .sync_create()
            .build();
        let fee = vbox(8);
        fee.append(&self.rates);
        fee.append(&custom);
        fee
    }

    /// The wallet can keep a label and a tag with the transaction.
    fn details(&self) -> gtk::Box {
        let details = hbox(12);
        let label_field = payment_field("Label (optional)", &self.label);
        label_field.set_hexpand(true);
        let tag_field = payment_field("Tag (optional)", &self.tag);
        tag_field.set_width_request(140);
        details.append(&label_field);
        details.append(&tag_field);
        details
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
        self.update_summary();
        recipient
    }

    fn remove_recipient(&self, row: &gtk::Box) {
        if self.recipients.borrow().len() < 2 {
            return;
        }
        self.recipients.borrow_mut().retain(|r| &r.row != row);
        self.rows.remove(row);
        self.update_remove_buttons();
        self.update_summary();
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
            .placeholder_text("Enter an address or contact")
            .width_chars(1)
            .max_width_chars(1)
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
            .placeholder_text("0.00")
            .xalign(1.0)
            .width_chars(1)
            .max_width_chars(1)
            .width_request(AMOUNT_WIDTH)
            .build();
        amount.add_css_class("numeric");
        amount.set_valign(gtk::Align::Start);
        let max = button("Max", &["payment-max"]);
        max.set_tooltip_text(Some("All the spendable coins, less the fee"));
        let remove = gtk::Button::from_icon_name("user-trash-symbolic");
        remove.add_css_class("flat");
        remove.add_css_class("payment-remove");
        remove.set_tooltip_text(Some("Remove recipient"));
        let buttons = hbox(GAP);
        buttons.set_valign(gtk::Align::Start);
        buttons.append(&max);
        buttons.append(&remove);
        self.buttons.add_widget(&buttons);
        let row = hbox(GAP);
        row.add_css_class("payment-recipient-row");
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
            form.update_summary();
        });
        recipient.address.connect_changed(move |_| typed());
        let totals = self.on(|form| form.update_summary());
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
        let max = if self
            .totals(&others)
            .is_some_and(|totals| totals.balance_after.is_some())
        {
            figures::max_amount(self.network, &others, self.rate(), spendable)
        } else {
            0
        };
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

    /// The amounts typed in the unit before, shown in the unit now.
    fn change_unit(&self) {
        let (before, now) = (self.unit.get(), self.app().unit());
        self.unit.set(now);
        for recipient in self.recipients.borrow().iter() {
            if let Some(sat) = format::parse_amount(&recipient.amount.text(), before) {
                recipient.amount.set_text(&format::typed_amount(sat, now));
            }
        }
        self.show_amount_title();
        self.update_summary();
    }

    /// Show the same summary widgets for as long as this payment is open.
    fn show_summary(&self) {
        self.update_summary();
        let app = self.app();
        app.set_selected_tx(None);
        app.show_details(
            "Payment Summary",
            &self.summary.body,
            &[self.summary.save.clone(), self.summary.review.clone()],
        );
    }

    /// Refresh the estimate without replacing the inspector or its buttons.
    fn update_summary(&self) {
        let Some(app) = self.app.upgrade() else {
            return;
        };
        let custom = self.rates.active_name().as_deref() == Some("custom");
        self.custom.set_visible(custom);
        let unit = self.unit.get();
        let amount = |sat| format::amount(sat, unit, self.network);
        let holdings = figures::balance(&app.portfolio(), self.network);
        self.spendable.set_text(&amount(holdings.spendable));
        let payments = self.payments();
        let complete = payments.len() == self.recipients.borrow().len();
        let amounts: Vec<u64> = payments.iter().map(|(_, sat)| *sat).collect();
        let totals = self.totals(&amounts);
        let ready = complete && totals.is_some_and(|totals| totals.balance_after.is_some());
        self.summary.review.set_sensitive(ready);
        self.summary.save.set_sensitive(ready);
        self.summary
            .count
            .set_text(&format::plural(payments.len() as i64, "recipient"));
        self.summary
            .subtotal
            .set_text(&totals.map_or_else(|| "—".into(), |totals| amount(totals.recipients)));
        let size = figures::payment_size(self.network, amounts.len().max(1));
        self.summary
            .rate
            .set_text(&format!("{} × {size} vB", format::fee_rate(self.rate())));
        self.summary.fee.set_text(&amount(size * self.rate()));
        let total = totals.filter(|_| !payments.is_empty());
        self.summary
            .total
            .set_text(&total.map_or_else(|| "—".into(), |totals| amount(totals.total)));
        self.summary.after.set_text(
            &total
                .and_then(|totals| totals.balance_after)
                .map_or_else(|| "—".into(), amount),
        );
        let exceeds =
            !payments.is_empty() && totals.is_none_or(|totals| totals.balance_after.is_none());
        if exceeds {
            self.summary.status.add_css_class("waiting");
        } else {
            self.summary.status.remove_css_class("waiting");
        }
        let status = if exceeds {
            "This payment exceeds the spendable balance."
        } else if !complete {
            "Enter an address and an amount for each recipient."
        } else {
            ""
        };
        self.summary.status.set_text(status);
        self.summary.status.set_visible(!status.is_empty());
    }

    /// Large amounts may parse individually but overflow when added.
    fn totals(&self, amounts: &[u64]) -> Option<PaymentTotals> {
        let size = figures::payment_size(self.network, amounts.len().max(1));
        amounts
            .iter()
            .try_fold(size * self.rate(), |total, sat| total.checked_add(*sat))?;
        let holdings = figures::balance(&self.app().portfolio(), self.network);
        Some(figures::payment_totals(
            self.network,
            amounts,
            self.rate(),
            holdings,
        ))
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
    pub fn fill_example(&self) -> gtk::Entry {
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
        first.amount.clone()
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

    /// Review a snapshot of the draft before signing.
    pub fn review_payment(&self) -> Option<gtk::Button> {
        let tx = self.prepared()?;
        let app = self.app();
        let weak = Rc::downgrade(&app);
        Some(transaction::review_dialog(&app, tx, true, move |tx| {
            if let Some(app) = weak.upgrade() {
                sign_payment(&app, tx);
            }
        }))
    }

    /// Freeze the draft as a transaction so review and signing show the same payment.
    fn prepared(&self) -> Option<Transaction> {
        let payments = self.payments();
        if payments.len() != self.recipients.borrow().len() {
            return None;
        }
        let amounts: Vec<u64> = payments.iter().map(|(_, sat)| *sat).collect();
        self.totals(&amounts)?.balance_after?;
        let note = self.label.text().trim().to_string();
        Some(mock::prepared(
            self.network,
            &payments,
            self.rate(),
            (!note.is_empty()).then_some(note),
            self.tags(),
        ))
    }
}

/// The signing prompt uses the transaction from the review, even if the draft changes.
fn sign_payment(app: &Rc<App>, tx: Transaction) {
    let amount = |value| format::amount(value, app.unit(), tx.network);
    let message = format!(
        "{} to {} on {}\nNetwork fee of {}\n\nThis demo simulates signing and sending. No funds will move.",
        amount(tx.amount - tx.fee),
        format::plural(tx.to.len() as i64, "recipient"),
        tx.network.chain(),
        amount(tx.fee)
    );
    let dialog = adw::AlertDialog::new(Some("Sign and send this payment?"), Some(&message));
    dialog.add_responses(&[("cancel", "Cancel"), ("sign", "Sign and Send")]);
    dialog.set_response_appearance("sign", adw::ResponseAppearance::Suggested);
    dialog.set_close_response("cancel");
    dialog.set_default_response(Some("cancel"));
    let weak = Rc::downgrade(app);
    dialog.connect_response(None, move |_, answer| {
        if let (Some(app), "sign") = (weak.upgrade(), answer) {
            sent(&app, tx.clone());
        }
    });
    dialog.present(Some(&app.window));
}

/// The amount, estimated cost, and actions of a draft payment.
struct Summary {
    body: gtk::Box,
    total: gtk::Label,
    subtotal: gtk::Label,
    count: gtk::Label,
    fee: gtk::Label,
    rate: gtk::Label,
    after: gtk::Label,
    status: gtk::Label,
    save: gtk::Button,
    review: gtk::Button,
}

impl Summary {
    fn new() -> Self {
        let body = vbox(16);
        body.add_css_class("payment-summary");
        let total_card = vbox(5);
        total_card.add_css_class("payment-total-card");
        total_card.append(&label("Estimated total debit", &["payment-field-title"]));
        let total = label("", &["numeric", "payment-total"]);
        total.set_wrap(true);
        total_card.append(&total);
        body.append(&total_card);

        let breakdown = vbox(10);
        breakdown.add_css_class("payment-breakdown");
        let (recipients, subtotal, count) = summary_line("Recipients");
        breakdown.append(&recipients);
        let (fees, fee, rate) = summary_line("Network fee");
        breakdown.append(&fees);
        breakdown.append(&gtk::Separator::new(gtk::Orientation::Horizontal));
        let (balance, after, _) = summary_line("Balance after payment");
        breakdown.append(&balance);
        body.append(&breakdown);

        let status = label("", &["payment-summary-status"]);
        status.set_wrap(true);
        body.append(&status);
        let save = button("Save Unsigned…", &["payment-summary-action"]);
        save.set_tooltip_text(Some("Prepare a transaction file for offline signing"));
        let review = button(
            "Review Payment…",
            &["suggested-action", "payment-summary-action"],
        );
        Self {
            body,
            total,
            subtotal,
            count,
            fee,
            rate,
            after,
            status,
            save,
            review,
        }
    }
}

/// An itemized amount with room for a count or rate below its label.
fn summary_line(title: &str) -> (gtk::Box, gtk::Label, gtk::Label) {
    let item = vbox(3);
    let line = hbox(8);
    let name = label(title, &["heading"]);
    name.set_wrap(true);
    name.set_max_width_chars(17);
    name.set_hexpand(true);
    let value = label("", &["numeric", "payment-breakdown-value"]);
    value.set_xalign(1.0);
    value.set_valign(gtk::Align::Start);
    line.append(&name);
    line.append(&value);
    item.append(&line);
    let detail = label("", &["caption", "payment-summary-detail"]);
    detail
        .bind_property("label", &detail, "visible")
        .transform_to(|_, value: String| Some(!value.is_empty()))
        .sync_create()
        .build();
    item.append(&detail);
    (item, value, detail)
}

/// The payment is sent: it joins the ledger, which shows it
fn sent(app: &Rc<App>, tx: crate::model::Transaction) {
    let tx = mock::sent(tx);
    let (id, network) = (tx.id.clone(), tx.network);
    app.update_portfolio(|p| {
        p.transactions.retain(|t| t.id != tx.id);
        p.transactions.push(tx);
    });
    *app.ledger.borrow_mut() = super::LedgerState::default();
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
