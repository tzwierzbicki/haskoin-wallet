//! The activity: the transactions by day, with a search and filters. A
//! row opens the details of its transaction.

use std::rc::Rc;

use adw::prelude::*;

use super::App;
use super::widgets::{
    self, Sign, amount, column, direction_badge, group, hbox, label, tag_pills, vbox,
};
use crate::format;
use crate::model::{Filter, Transaction, search_matches};

/// The filters of the toggle group, by name
const FILTERS: [(&str, &str); 5] = [
    ("all", "All"),
    ("incoming", "Incoming"),
    ("outgoing", "Outgoing"),
    ("pending", "Pending"),
    ("untagged", "Untagged"),
];

fn filter_named(name: &str) -> Filter {
    match name {
        "incoming" => Filter::Incoming,
        "outgoing" => Filter::Outgoing,
        "pending" => Filter::Pending,
        "untagged" => Filter::Untagged,
        _ => Filter::All,
    }
}

fn name_of(filter: &Filter) -> &'static str {
    match filter {
        Filter::Incoming => "incoming",
        Filter::Outgoing => "outgoing",
        Filter::Pending => "pending",
        Filter::Untagged => "untagged",
        Filter::All | Filter::Tag(_) => "all",
    }
}

/// The widgets that choose what the list shows
struct Choice {
    search: gtk::SearchEntry,
    toggles: adw::ToggleGroup,
    tags: gtk::DropDown,
    tag_names: Vec<String>,
}

impl Choice {
    fn new(app: &App, filter: &Filter) -> Choice {
        let search = gtk::SearchEntry::builder()
            .placeholder_text("Search labels, contacts, addresses and ids")
            .hexpand(true)
            .build();
        let toggles = adw::ToggleGroup::new();
        for (name, title) in FILTERS {
            toggles.add(adw::Toggle::builder().name(name).label(title).build());
        }
        toggles.set_active_name(Some(name_of(filter)));
        let tag_names: Vec<String> = app.data().tags.iter().map(|t| t.name.clone()).collect();
        let mut options = vec!["Any Tag"];
        options.extend(tag_names.iter().map(String::as_str));
        let tags = gtk::DropDown::from_strings(&options);
        tags.set_valign(gtk::Align::Center);
        if let Filter::Tag(tag) = filter {
            let index = tag_names.iter().position(|t| t == tag).map_or(0, |i| i + 1);
            tags.set_selected(index as u32);
        }
        Choice {
            search,
            toggles,
            tags,
            tag_names,
        }
    }

    fn keeps(&self, app: &App, tx: &Transaction) -> bool {
        let data = app.data();
        let toggle = filter_named(&self.toggles.active_name().unwrap_or_default());
        let tag = self
            .tag_names
            .get((self.tags.selected() as usize).wrapping_sub(1))
            .map(|tag| Filter::Tag(tag.clone()));
        toggle.keeps(&data, tx)
            && tag.is_none_or(|tag| tag.keeps(&data, tx))
            && search_matches(&data, tx, &self.search.text())
    }

    fn widget(&self) -> gtk::Box {
        // On a narrow window, the tags go under the toggles
        let filters = adw::WrapBox::builder()
            .child_spacing(8)
            .line_spacing(8)
            .build();
        self.toggles.set_can_shrink(false);
        filters.append(&self.toggles);
        filters.append(&self.tags);
        let choice = vbox(10);
        choice.append(&self.search);
        choice.append(&filters);
        choice
    }
}

pub fn page(app: &Rc<App>, filter: Filter) -> adw::NavigationPage {
    let choice = Rc::new(Choice::new(app, &filter));
    let days = vbox(24);
    let column = column();
    column.append(&choice.widget());
    column.append(&days);

    let fill = {
        let (weak, choice, days) = (Rc::downgrade(app), choice.clone(), days.clone());
        move || {
            if let Some(app) = weak.upgrade() {
                fill_days(&app, &choice, &days);
            }
        }
    };
    fill();
    let refill = Rc::new(fill);
    let again = refill.clone();
    choice.search.connect_search_changed(move |_| again());
    let again = refill.clone();
    choice.toggles.connect_active_name_notify(move |_| again());
    choice.tags.connect_selected_notify(move |_| refill());
    widgets::page("Activity", &column).page
}

/// A group of rows for each day, the newest first
fn fill_days(app: &Rc<App>, choice: &Choice, days: &gtk::Box) {
    while let Some(child) = days.first_child() {
        days.remove(&child);
    }
    let (txs, balances, now) = {
        let portfolio = app.portfolio();
        let txs: Vec<Transaction> = portfolio
            .newest_first()
            .into_iter()
            .filter(|tx| choice.keeps(app, tx))
            .cloned()
            .collect();
        (txs, portfolio.balances_after(), app.data().now)
    };
    if txs.is_empty() {
        let empty = adw::StatusPage::builder()
            .icon_name("edit-find-symbolic")
            .title("No transactions")
            .description("No transaction of this portfolio matches the search and the filters.")
            .build();
        empty.add_css_class("compact");
        days.append(&empty);
        return;
    }
    for day in txs.chunk_by(|a, b| a.time.day() == b.time.day()) {
        let group = group(&format::day_heading(day[0].time, now));
        for tx in day {
            group.add(&row(app, tx, balances.get(&tx.id).copied(), false));
        }
        days.append(&group);
    }
}

/// A transaction in a list: its direction, what it is for, its time, id
/// and status, its tags, its amount, and the balance after it. A row under
/// the heading of its day has no date.
pub fn row(app: &Rc<App>, tx: &Transaction, balance: Option<u64>, dated: bool) -> adw::ActionRow {
    let (title, tags) = {
        let data = app.data();
        (data.title_of(tx), data.tags_of(tx))
    };
    let when = if dated {
        format!("{} {}", format::date(tx.time), format::clock(tx.time))
    } else {
        format::clock(tx.time)
    };
    let row = adw::ActionRow::builder()
        .title(&title)
        .subtitle(format!(
            "{when} · {} · {}",
            format::short_id(&tx.id),
            format::status(tx.status)
        ))
        .use_markup(false)
        .title_lines(1)
        .subtitle_lines(1)
        .activatable(true)
        .build();
    row.add_css_class("transaction-row");
    row.add_prefix(&direction_badge(tx));
    if !tags.is_empty() {
        row.add_suffix(&tag_pills(app, &tags));
    }
    let amounts = vbox(2);
    amounts.set_valign(gtk::Align::Center);
    amounts.append(&amount(app, tx.amount, tx.network, Sign::Of(tx.direction)));
    if let Some(balance) = balance {
        let after = amount(app, balance, tx.network, Sign::None);
        after.add_css_class("caption");
        after.add_css_class("dim-label");
        let line = hbox(4);
        line.set_halign(gtk::Align::End);
        line.append(&label("balance", &["caption", "dim-label"]));
        line.append(&after);
        amounts.append(&line);
    }
    row.add_suffix(&amounts);
    let (weak, id) = (Rc::downgrade(app), tx.id.clone());
    row.connect_activated(move |_| {
        if let Some(app) = weak.upgrade() {
            app.open_transaction(&id);
        }
    });
    row
}
