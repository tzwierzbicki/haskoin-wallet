//! The tags: a card for each, in its colour, with what it sorts. A click
//! shows the transactions it sorts.

use std::rc::Rc;

use adw::prelude::*;

use super::App;
use super::widgets::{self, column, hbox, label, tag_pill, vbox};
use crate::format;
use crate::model::{Filter, Tag};

pub fn page(app: &Rc<App>) -> adw::NavigationPage {
    let column = column();
    let intro = label(
        "A tag sorts payments, addresses and contacts, for your accounts and reports. A tag can also lock the coins at its addresses.",
        &["dim-label"],
    );
    intro.set_wrap(true);
    column.append(&intro);
    let cards = gtk::FlowBox::builder()
        .selection_mode(gtk::SelectionMode::None)
        .column_spacing(12)
        .row_spacing(12)
        .min_children_per_line(1)
        .max_children_per_line(3)
        .homogeneous(true)
        .build();
    let tags = app.data().tags.clone();
    for tag in &tags {
        cards.append(&card(app, tag));
    }
    column.append(&cards);
    widgets::page("Tags", &column).page
}

fn card(app: &Rc<App>, tag: &Tag) -> gtk::Button {
    let (transactions, contacts) = {
        let data = app.data();
        let portfolio = data.portfolio(app.active());
        let filter = Filter::Tag(tag.name.clone());
        let transactions = portfolio
            .transactions
            .iter()
            .filter(|tx| filter.keeps(&data, tx))
            .count();
        let contacts = data
            .contacts
            .iter()
            .filter(|c| c.tags.contains(&tag.name))
            .count();
        (transactions, contacts)
    };
    let top = hbox(8);
    let pill = tag_pill(app, &tag.name);
    pill.add_css_class("large");
    top.append(&pill);
    let spacer = hbox(0);
    spacer.set_hexpand(true);
    top.append(&spacer);
    if tag.locks_coins {
        let lock = gtk::Image::from_icon_name("changes-prevent-symbolic");
        lock.set_tooltip_text(Some("Locks the coins at its addresses"));
        lock.add_css_class("dim-label");
        top.append(&lock);
    }
    let counts = vbox(2);
    counts.append(&label(
        &format::plural(transactions as i64, "transaction"),
        &["heading"],
    ));
    let others = format!(
        "{}, {}",
        format::plural(tag.addresses as i64, "address"),
        format::plural(contacts as i64, "contact")
    );
    counts.append(&label(&others, &["caption", "dim-label"]));
    if tag.locks_coins {
        counts.append(&label("locks its coins", &["caption", "dim-label"]));
    }
    let stripe = hbox(0);
    stripe.set_css_classes(&["tag-stripe", tag.colour.css_class()]);
    let content = vbox(14);
    content.append(&stripe);
    content.append(&top);
    content.append(&counts);
    let card = gtk::Button::builder().child(&content).build();
    card.add_css_class("card");
    card.add_css_class("tag-card");
    card.set_tooltip_text(Some(&format!("Show the transactions tagged {}", tag.name)));
    let (weak, name) = (Rc::downgrade(app), tag.name.clone());
    card.connect_clicked(move |_| {
        if let Some(app) = weak.upgrade() {
            app.show_activity(Filter::Tag(name.clone()));
        }
    });
    card
}
