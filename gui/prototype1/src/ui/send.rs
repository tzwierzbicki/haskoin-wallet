//! Send, in steps: the recipients, the fee rate, the review as hw shows
//! the transaction before the mnemonic, then the end of a payment sent.

use std::cell::{Cell, RefCell};
use std::f64::consts::PI;
use std::rc::{Rc, Weak};

use adw::prelude::*;

use super::widgets::{self, Sign, amount, button, column, group, hbox, label, vbox};
use super::{App, transaction};
use crate::model::{Contact, Network, Transaction, Unit};
use crate::{format, mock};

/// What hw says before it asks for the mnemonic of a payment
const SIGN_AND_SEND: &str = "Typing the mnemonic signs this transaction and sends it to the network. This cannot be undone.";

#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Step {
    Recipients,
    Fee,
    Review,
    Done,
}

impl Step {
    fn name(self) -> &'static str {
        match self {
            Step::Recipients => "recipients",
            Step::Fee => "fee",
            Step::Review => "review",
            Step::Done => "done",
        }
    }
}

pub struct Flow {
    app: Weak<App>,
    me: Weak<Flow>,
    stack: gtk::Stack,
    indicator: gtk::Box,
    networks: Vec<Network>,
    network: adw::ComboRow,
    pub recipients: RefCell<Vec<Rc<Recipient>>>,
    recipients_box: gtk::Box,
    label: adw::EntryRow,
    tag: adw::ComboRow,
    tag_names: Vec<String>,
    to_fee: gtk::Button,
    rate: Cell<u64>,
    fee_cards: gtk::Box,
    custom: adw::SpinRow,
    review: gtk::Box,
    done: gtk::Box,
    /// The buttons of each step, at the bottom of the page
    buttons: gtk::Stack,
    prepared: RefCell<Option<Transaction>>,
}

/// A recipient: an address, with the contacts that match what is typed,
/// and an amount in a unit
pub struct Recipient {
    group: adw::PreferencesGroup,
    pub address: adw::EntryRow,
    pub amount: adw::EntryRow,
    unit: gtk::DropDown,
    pub suggestions: Vec<(Contact, adw::ActionRow)>,
}

impl Recipient {
    fn unit(&self) -> Unit {
        Unit::ALL[self.unit.selected() as usize]
    }

    /// The address and the amount in sat, once both are given
    fn payment(&self) -> Option<(String, u64)> {
        let address = self.address.text().trim().to_string();
        let sat = format::parse_amount(&self.amount.text(), self.unit())?;
        (!address.is_empty() && sat > 0).then_some((address, sat))
    }
}

impl Flow {
    pub fn new(app: &Rc<App>) -> Rc<Flow> {
        let networks = app.portfolio().networks.clone();
        let names: Vec<&str> = networks.iter().map(|n| n.name()).collect();
        let tag_names: Vec<String> = app.data().tags.iter().map(|t| t.name.clone()).collect();
        let mut tag_options = vec!["none"];
        tag_options.extend(tag_names.iter().map(String::as_str));
        let tag_model = gtk::StringList::new(&tag_options);
        let custom = adw::SpinRow::with_range(1.0, 1000.0, 1.0);
        custom.set_title("Custom fee rate");
        custom.set_subtitle("In sat/vB. hw asks before it uses a rate above 100 sat/vB.");
        custom.set_visible(false);
        let flow = Rc::new_cyclic(|me| Flow {
            app: Rc::downgrade(app),
            me: me.clone(),
            stack: gtk::Stack::builder()
                .transition_type(gtk::StackTransitionType::SlideLeftRight)
                .vhomogeneous(false)
                .build(),
            indicator: hbox(8),
            networks,
            network: adw::ComboRow::builder()
                .title("Network")
                .model(&gtk::StringList::new(&names))
                .build(),
            recipients: RefCell::new(Vec::new()),
            recipients_box: vbox(18),
            label: adw::EntryRow::builder().title("Label").build(),
            tag: adw::ComboRow::builder()
                .title("Tag")
                .model(&tag_model)
                .build(),
            tag_names,
            to_fee: button("Next: Fee Rate", &["pill", "suggested-action"]),
            rate: Cell::new(0),
            fee_cards: hbox(12),
            custom,
            review: vbox(24),
            done: vbox(16),
            buttons: gtk::Stack::builder()
                .transition_type(gtk::StackTransitionType::Crossfade)
                .build(),
            prepared: RefCell::new(None),
        });
        flow.build_steps();
        flow.connect();
        flow.reset_recipients();
        flow.go(Step::Recipients);
        flow
    }

    pub fn page(&self) -> adw::NavigationPage {
        let column = column();
        if self.networks.is_empty() {
            column.append(
                &adw::StatusPage::builder()
                    .icon_name("send-to-symbolic")
                    .title("Nothing to send")
                    .description("This portfolio has no coins yet.")
                    .build(),
            );
            return widgets::page("Send", &column).page;
        }
        column.append(&self.indicator);
        column.append(&self.stack);
        let frame = widgets::page("Send", &column);
        let bar = adw::Clamp::builder()
            .maximum_size(880)
            .tightening_threshold(600)
            .child(&self.buttons)
            .build();
        bar.add_css_class("step-buttons");
        frame.view.add_bottom_bar(&bar);
        frame.page
    }

    fn app(&self) -> Rc<App> {
        self.app.upgrade().expect("the app outlives its pages")
    }

    fn network(&self) -> Network {
        self.networks
            .get(self.network.selected() as usize)
            .copied()
            .unwrap_or(Network::Btc)
    }

    /// Run `f` on the flow from a signal, while the flow is alive
    fn on(&self, f: impl Fn(&Rc<Flow>) + 'static) -> impl Fn() + 'static {
        let me = self.me.clone();
        move || {
            if let Some(flow) = me.upgrade() {
                f(&flow);
            }
        }
    }

    fn build_steps(&self) {
        let payment = group("Pay From");
        payment.add(&self.network);
        let about = group("About the Payment");
        about.set_description(Some(
            "The label and the tag go with the payment into the wallet.",
        ));
        about.add(&self.label);
        about.add(&self.tag);
        let add = button("Add a Recipient", &["flat"]);
        add.set_halign(gtk::Align::Start);
        let more = self.on(|flow| flow.add_recipient());
        add.connect_clicked(move |_| more());
        let recipients = vbox(24);
        recipients.append(&payment);
        recipients.append(&self.recipients_box);
        recipients.append(&add);
        recipients.append(&about);
        self.stack
            .add_named(&recipients, Some(Step::Recipients.name()));
        self.buttons
            .add_named(&nav(None, &[&self.to_fee]), Some(Step::Recipients.name()));

        let fee = vbox(24);
        let intro = label(
            "The fee rates of recent blocks, as the server reports them. A higher rate gets a block sooner.",
            &["dim-label"],
        );
        intro.set_wrap(true);
        fee.append(&intro);
        self.fee_cards.set_homogeneous(true);
        fee.append(&self.fee_cards);
        let custom = group("");
        custom.add(&self.custom);
        fee.append(&custom);
        let to_review = button("Next: Review", &["pill", "suggested-action"]);
        let next = self.on(|flow| flow.go(Step::Review));
        to_review.connect_clicked(move |_| next());
        self.stack.add_named(&fee, Some(Step::Fee.name()));
        let buttons = nav(Some(self.back_to(Step::Recipients)), &[&to_review]);
        self.buttons.add_named(&buttons, Some(Step::Fee.name()));

        let offline = button("Save for an Offline Computer…", &["pill"]);
        let save = self.on(|flow| {
            if let Some(tx) = flow.prepared.borrow().as_ref() {
                transaction::export(&flow.app(), &tx.id);
            }
        });
        offline.connect_clicked(move |_| save());
        let sign = button("Sign and Send…", &["pill", "suggested-action"]);
        let ask = self.on(|flow| flow.sign_and_send());
        sign.connect_clicked(move |_| ask());
        self.stack
            .add_named(&self.review, Some(Step::Review.name()));
        let buttons = nav(Some(self.back_to(Step::Fee)), &[&offline, &sign]);
        self.buttons.add_named(&buttons, Some(Step::Review.name()));

        self.done.set_valign(gtk::Align::Center);
        self.stack.add_named(&self.done, Some(Step::Done.name()));
    }

    fn back_to(&self, step: Step) -> gtk::Button {
        let back = button("Back", &["pill", "flat"]);
        let go = self.on(move |flow| flow.go(step));
        back.connect_clicked(move |_| go());
        back
    }

    fn connect(&self) {
        let reset = self.on(|flow| flow.reset_recipients());
        self.network.connect_selected_notify(move |_| reset());
        let next = self.on(|flow| flow.go(Step::Fee));
        self.to_fee.connect_clicked(move |_| next());
        let custom = self.on(|flow| flow.rate.set(flow.custom.value() as u64));
        self.custom.connect_value_notify(move |_| custom());
    }

    fn reset_recipients(&self) {
        for recipient in self.recipients.take() {
            self.recipients_box.remove(&recipient.group);
        }
        self.add_recipient();
    }

    fn add_recipient(&self) {
        let recipient = self.recipient(self.recipients.borrow().len());
        self.recipients_box.append(&recipient.group);
        self.recipients.borrow_mut().push(recipient);
        self.check();
    }

    fn remove_recipient(&self, group: &adw::PreferencesGroup) {
        self.recipients.borrow_mut().retain(|r| &r.group != group);
        self.recipients_box.remove(group);
        self.check();
    }

    fn recipient(&self, index: usize) -> Rc<Recipient> {
        let app = self.app();
        let network = self.network();
        let group = group(&format!("Recipient {}", index + 1));
        if index > 0 {
            let remove = gtk::Button::from_icon_name("user-trash-symbolic");
            remove.add_css_class("flat");
            remove.set_tooltip_text(Some("Remove the Recipient"));
            let (me, weak) = (self.me.clone(), group.downgrade());
            remove.connect_clicked(move |_| {
                if let (Some(flow), Some(group)) = (me.upgrade(), weak.upgrade()) {
                    flow.remove_recipient(&group);
                }
            });
            group.set_header_suffix(Some(&remove));
        }
        let address = adw::EntryRow::builder().title("Address or contact").build();
        address.add_css_class("monospace-entry");
        group.add(&address);
        let contacts: Vec<Contact> = app
            .data()
            .contacts
            .iter()
            .filter(|c| c.network == network)
            .cloned()
            .collect();
        let suggestions: Vec<(Contact, adw::ActionRow)> = contacts
            .into_iter()
            .map(|contact| {
                let row = suggestion_row(&contact);
                group.add(&row);
                (contact, row)
            })
            .collect();
        let units: Vec<&str> = Unit::ALL
            .iter()
            .map(|&u| format::unit_name(u, network))
            .collect();
        let unit = gtk::DropDown::from_strings(&units);
        unit.set_valign(gtk::Align::Center);
        unit.add_css_class("flat");
        let max = button("Max", &["flat"]);
        max.set_tooltip_text(Some("All the spendable coins, less the fee"));
        let amount = adw::EntryRow::builder()
            .title("Amount")
            .input_purpose(gtk::InputPurpose::Number)
            .build();
        amount.add_css_class("numeric");
        amount.add_suffix(&unit);
        amount.add_suffix(&max);
        group.add(&amount);
        let recipient = Rc::new(Recipient {
            group,
            address,
            amount,
            unit,
            suggestions,
        });
        self.connect_recipient(&recipient, &max);
        recipient
    }

    fn connect_recipient(&self, recipient: &Rc<Recipient>, max: &gtk::Button) {
        let weak = Rc::downgrade(recipient);
        let suggest = self.on(move |flow| {
            if let Some(recipient) = weak.upgrade() {
                flow.suggest(&recipient);
            }
            flow.check();
        });
        recipient.address.connect_changed(move |_| suggest());
        let check = self.on(|flow| flow.check());
        recipient.amount.connect_changed(move |_| check());
        let check = self.on(|flow| flow.check());
        recipient.unit.connect_selected_notify(move |_| check());
        for (contact, row) in &recipient.suggestions {
            let (weak, contact) = (Rc::downgrade(recipient), contact.clone());
            let pick = self.on(move |flow| {
                if let Some(recipient) = weak.upgrade() {
                    flow.pick(&recipient, &contact);
                }
            });
            row.connect_activated(move |_| pick());
        }
        let weak = Rc::downgrade(recipient);
        let fill = self.on(move |flow| {
            if let Some(recipient) = weak.upgrade() {
                flow.fill_max(&recipient);
            }
        });
        max.connect_clicked(move |_| fill());
    }

    /// Offer the contacts whose name or address starts with what is typed
    fn suggest(&self, recipient: &Recipient) {
        let app = self.app();
        let typed = recipient.address.text();
        let data = app.data();
        let matching = data.contacts_matching(self.network(), &typed);
        let exact = data.contact_at(typed.trim()).is_some();
        for (contact, row) in &recipient.suggestions {
            let offered = !exact && matching.iter().any(|m| m.address == contact.address);
            row.set_visible(offered);
        }
    }

    /// Pay a contact: its address, and its tag for the payment
    fn pick(&self, recipient: &Recipient, contact: &Contact) {
        recipient.address.set_text(&contact.address);
        if let Some(index) = contact
            .tags
            .first()
            .and_then(|tag| self.tag_names.iter().position(|t| t == tag))
        {
            self.tag.set_selected(index as u32 + 1);
        }
        recipient.amount.grab_focus();
    }

    /// The spendable coins, less the fee at the median rate and what the
    /// other recipients get
    fn fill_max(&self, recipient: &Recipient) {
        let app = self.app();
        let network = self.network();
        let spendable = app.portfolio().holdings(network).spendable;
        let others: u64 = self
            .recipients
            .borrow()
            .iter()
            .filter(|r| !std::ptr::eq(r.as_ref(), recipient))
            .filter_map(|r| r.payment().map(|p| p.1))
            .sum();
        let fee = mock::prepared(
            network,
            &self.payments(),
            mock::fee_rates(network)[1],
            None,
            Vec::new(),
        )
        .fee;
        let max = spendable.saturating_sub(fee + others);
        recipient
            .amount
            .set_text(&format::typed_amount(max, recipient.unit()));
    }

    fn payments(&self) -> Vec<(String, u64)> {
        self.recipients
            .borrow()
            .iter()
            .filter_map(|r| r.payment())
            .collect()
    }

    /// The fee step opens once every recipient has an address and an amount
    fn check(&self) {
        let recipients = self.recipients.borrow();
        let ready = !recipients.is_empty() && recipients.iter().all(|r| r.payment().is_some());
        self.to_fee.set_sensitive(ready);
    }

    pub fn go(&self, step: Step) {
        match step {
            Step::Fee => self.show_fee_cards(),
            Step::Review => self.show_review(),
            Step::Recipients | Step::Done => {}
        }
        self.stack.set_visible_child_name(step.name());
        if step != Step::Done {
            self.buttons.set_visible_child_name(step.name());
        }
        self.buttons.set_visible(step != Step::Done);
        self.show_indicator(step);
    }

    fn show_indicator(&self, step: Step) {
        while let Some(child) = self.indicator.first_child() {
            self.indicator.remove(&child);
        }
        let steps = [Step::Recipients, Step::Fee, Step::Review];
        self.indicator.set_visible(step != Step::Done);
        let at = steps.iter().position(|s| *s == step).unwrap_or(steps.len());
        for (i, title) in ["Recipients", "Fee Rate", "Review"].iter().enumerate() {
            let state = if i < at {
                "done"
            } else if i == at {
                "current"
            } else {
                "next"
            };
            let number = label(
                &if i < at {
                    "✓".to_string()
                } else {
                    (i + 1).to_string()
                },
                &["step-number"],
            );
            number.set_xalign(0.5);
            let item = hbox(8);
            item.set_css_classes(&["step", state]);
            item.append(&number);
            item.append(&label(title, &["step-title"]));
            self.indicator.append(&item);
            if i + 1 < steps.len() {
                let line = gtk::Separator::new(gtk::Orientation::Horizontal);
                line.set_hexpand(true);
                line.set_valign(gtk::Align::Center);
                self.indicator.append(&line);
            }
        }
    }

    /// A card for the low, median and high fee rates of recent blocks, and
    /// one for a rate of one's own
    fn show_fee_cards(&self) {
        let app = self.app();
        let network = self.network();
        while let Some(child) = self.fee_cards.first_child() {
            self.fee_cards.remove(&child);
        }
        let payments = self.payments();
        let rates = mock::fee_rates(network);
        if self.rate.get() == 0 {
            self.rate.set(rates[1]);
        }
        let mut group: Option<gtk::ToggleButton> = None;
        let choices = [
            ("Low", Some(rates[0])),
            ("Median", Some(rates[1])),
            ("High", Some(rates[2])),
            ("Custom", None),
        ];
        let custom_rate = !rates.contains(&self.rate.get());
        for (name, rate) in choices {
            let content = vbox(4);
            content.append(&label(name, &["caption-heading", "dim-label"]));
            match rate {
                Some(rate) => {
                    content.append(&label(&format::fee_rate(rate), &["title-3", "numeric"]));
                    let fee = mock::prepared(network, &payments, rate, None, Vec::new()).fee;
                    let fee = amount(&app, fee, network, Sign::None);
                    fee.set_xalign(0.0);
                    fee.add_css_class("caption");
                    content.append(&fee);
                }
                None => {
                    content.append(&label("Your rate", &["title-3"]));
                    content.append(&label("Any sat/vB", &["caption", "dim-label"]));
                }
            }
            let card = gtk::ToggleButton::builder().child(&content).build();
            card.add_css_class("fee-card");
            card.set_group(group.as_ref());
            card.set_active(rate.map_or(custom_rate, |r| r == self.rate.get() && !custom_rate));
            let choose = self.on(move |flow| match rate {
                Some(rate) => {
                    flow.rate.set(rate);
                    flow.custom.set_visible(false);
                }
                None => {
                    flow.custom.set_visible(true);
                    flow.rate.set(flow.custom.value() as u64);
                }
            });
            card.connect_toggled(move |card| {
                if card.is_active() {
                    choose();
                }
            });
            group.get_or_insert(card.clone());
            self.fee_cards.append(&card);
        }
        self.custom.set_visible(custom_rate);
        if !custom_rate {
            self.custom.set_value(rates[1] as f64);
        }
    }

    /// The transaction as hw shows it before the mnemonic
    fn show_review(&self) {
        let app = self.app();
        let note = self.label.text().trim().to_string();
        let tags: Vec<String> = (self.tag.selected() as usize)
            .checked_sub(1)
            .and_then(|i| self.tag_names.get(i))
            .cloned()
            .into_iter()
            .collect();
        let tx = mock::prepared(
            self.network(),
            &self.payments(),
            self.rate.get(),
            (!note.is_empty()).then_some(note),
            tags,
        );
        while let Some(child) = self.review.first_child() {
            self.review.remove(&child);
        }
        self.review.append(&transaction::summary(&app, &tx));
        let warning = hbox(12);
        warning.add_css_class("card");
        warning.add_css_class("warning-card");
        warning.append(&gtk::Image::from_icon_name("dialog-warning-symbolic"));
        let words = label(SIGN_AND_SEND, &[]);
        words.set_wrap(true);
        warning.append(&words);
        self.review.append(&warning);
        for group in transaction::view(&app, &tx, false) {
            self.review.append(&group);
        }
        *self.prepared.borrow_mut() = Some(tx);
    }

    pub fn sign_and_send(&self) {
        let app = self.app();
        let sent = self.on(|flow| flow.sent());
        transaction::ask_mnemonic(&app, "Sign and Send", SIGN_AND_SEND, "Sign and Send", sent);
    }

    /// The payment is sent: it joins the wallet, and the flow ends on a
    /// short animation
    pub fn sent(&self) {
        let app = self.app();
        let Some(tx) = self.prepared.take() else {
            return;
        };
        let tx = mock::sent(tx);
        let id = tx.id.clone();
        app.update_portfolio(|p| {
            p.transactions.retain(|t| t.id != tx.id);
            p.transactions.push(tx);
        });
        while let Some(child) = self.done.first_child() {
            self.done.remove(&child);
        }
        let check = success_mark();
        self.done.append(&check);
        let title = label("Sent", &["title-1"]);
        title.set_xalign(0.5);
        self.done.append(&title);
        let txid = label(
            &format!("txid {}", format::short_id(&id)),
            &["monospace", "dim-label"],
        );
        txid.set_xalign(0.5);
        self.done.append(&txid);
        let note = label(
            "The network has the payment. hw syncs the wallet after it, so its change is a coin of the wallet at once.",
            &["dim-label"],
        );
        note.set_wrap(true);
        note.set_justify(gtk::Justification::Center);
        note.set_xalign(0.5);
        note.set_max_width_chars(48);
        note.set_halign(gtk::Align::Center);
        self.done.append(&note);
        let see = button("See the Transaction", &["pill", "suggested-action"]);
        let weak = Rc::downgrade(&app);
        see.connect_clicked(move |_| {
            if let Some(app) = weak.upgrade() {
                app.open_transaction(&id);
            }
        });
        see.set_halign(gtk::Align::Center);
        self.done.append(&see);
        self.go(Step::Done);
    }
}

fn suggestion_row(contact: &Contact) -> adw::ActionRow {
    let row = adw::ActionRow::builder()
        .title(&contact.name)
        .subtitle(format::address_groups(&contact.address))
        .use_markup(false)
        .activatable(true)
        .visible(false)
        .build();
    row.add_css_class("suggestion");
    row.add_prefix(&adw::Avatar::new(32, Some(&contact.name), true));
    row.add_suffix(&gtk::Image::from_icon_name("go-next-symbolic"));
    row
}

/// The buttons at the end of a step: Back on the left, the rest on the right
fn nav(back: Option<gtk::Button>, next: &[&gtk::Button]) -> gtk::Box {
    let row = hbox(10);
    let spacer = hbox(0);
    spacer.set_hexpand(true);
    if let Some(back) = back {
        row.append(&back);
    }
    row.append(&spacer);
    for button in next {
        row.append(*button);
    }
    row
}

/// A circle that pops in, a ring that ripples out, and a check that draws
/// itself
fn success_mark() -> gtk::DrawingArea {
    let area = gtk::DrawingArea::new();
    area.set_content_width(140);
    area.set_content_height(140);
    area.set_halign(gtk::Align::Center);
    area.add_css_class("success-mark");
    let progress = Rc::new(Cell::new(0.0));
    let drawn = progress.clone();
    area.set_draw_func(move |area, cr, w, h| {
        let p: f64 = drawn.get();
        let colour = area.color();
        let (r, g, b) = (
            colour.red().into(),
            colour.green().into(),
            colour.blue().into(),
        );
        let (cx, cy) = (f64::from(w) / 2.0, f64::from(h) / 2.0);
        let pop = (p * 1.8).min(1.0);
        let radius = 44.0 * ease_out_back(pop);
        // The ripple
        let ripple = ((p - 0.25) / 0.75).clamp(0.0, 1.0);
        if ripple > 0.0 && ripple < 1.0 {
            cr.set_source_rgba(r, g, b, 0.35 * (1.0 - ripple));
            cr.set_line_width(3.0);
            cr.arc(cx, cy, 44.0 + 24.0 * ripple, 0.0, 2.0 * PI);
            cr.stroke().ok();
        }
        cr.set_source_rgb(r, g, b);
        cr.arc(cx, cy, radius.max(0.0), 0.0, 2.0 * PI);
        cr.fill().ok();
        // The check, drawn from its left end
        let stroke = ((p - 0.45) / 0.45).clamp(0.0, 1.0);
        if stroke > 0.0 {
            let points = [
                (cx - 18.0, cy + 1.0),
                (cx - 5.0, cy + 14.0),
                (cx + 20.0, cy - 12.0),
            ];
            let first = 18.4;
            let second = 35.4;
            let length = stroke * (first + second);
            cr.set_source_rgb(1.0, 1.0, 1.0);
            cr.set_line_width(7.0);
            cr.set_line_cap(gtk::cairo::LineCap::Round);
            cr.set_line_join(gtk::cairo::LineJoin::Round);
            cr.move_to(points[0].0, points[0].1);
            let t = (length / first).min(1.0);
            cr.line_to(
                lerp(points[0], points[1], t).0,
                lerp(points[0], points[1], t).1,
            );
            if length > first {
                let t = (length - first) / second;
                cr.line_to(
                    lerp(points[1], points[2], t).0,
                    lerp(points[1], points[2], t).1,
                );
            }
            cr.stroke().ok();
        }
    });
    let weak = area.downgrade();
    let target = adw::CallbackAnimationTarget::new(move |value| {
        progress.set(value);
        if let Some(area) = weak.upgrade() {
            area.queue_draw();
        }
    });
    let animation = adw::TimedAnimation::new(&area, 0.0, 1.0, 1100, target);
    animation.set_easing(adw::Easing::Linear);
    animation.play();
    area
}

fn ease_out_back(t: f64) -> f64 {
    let (c1, c3) = (1.70158, 2.70158);
    1.0 + c3 * (t - 1.0).powi(3) + c1 * (t - 1.0).powi(2)
}

fn lerp(a: (f64, f64), b: (f64, f64), t: f64) -> (f64, f64) {
    (a.0 + (b.0 - a.0) * t, a.1 + (b.1 - a.1) * t)
}
