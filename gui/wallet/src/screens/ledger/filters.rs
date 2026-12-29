//! Filter the full network history in memory. Keep the original row index so
//! both the register and the inspector read the balance supplied by hw.

use super::{Row, record, tag};
use adw::prelude::*;
use gtk::{gio, glib};
use hw_client::Transaction;
use std::{cell::RefCell, collections::BTreeMap, rc::Rc, sync::Arc};

use crate::{
    screens::wrapped,
    state::{activity, directory::Match},
};

#[derive(Clone, Copy, PartialEq, Eq)]
enum Kind {
    All,
    Incoming,
    Outgoing,
    Pending,
    Untagged,
}

const KINDS: [(Kind, &str); 5] = [
    (Kind::All, "All"),
    (Kind::Incoming, "Incoming"),
    (Kind::Outgoing, "Outgoing"),
    (Kind::Pending, "Pending"),
    (Kind::Untagged, "Untagged"),
];

fn tag_names(tx: &Transaction) -> impl Iterator<Item = &str> {
    activity::tags(tx).map(|tag| tag.name.as_str())
}

struct Query {
    kind: Kind,
    tag: Option<String>,
    words: Vec<String>,
    directory: Option<Match>,
}

impl Query {
    fn matches(&self, tx: &Transaction, search: &str) -> bool {
        let keep = match self.kind {
            Kind::All => true,
            Kind::Incoming => tx.direction == "incoming",
            Kind::Outgoing => tx.direction == "outgoing",
            Kind::Pending => tx.pending.is_some(),
            Kind::Untagged => tag_names(tx).next().is_none(),
        };
        keep && self
            .tag
            .as_ref()
            .is_none_or(|tag| tag_names(tx).any(|name| name == tag))
            && self.words.iter().all(|word| search.contains(word))
            && self
                .directory
                .as_ref()
                .is_none_or(|scope| matches_directory(tx, scope))
    }
}

fn matches_directory(tx: &Transaction, scope: &Match) -> bool {
    match scope {
        Match::Contact(address) => {
            tx.own_inputs.contains_key(address)
                || tx.own_outputs.contains_key(address)
                || tx.other_inputs.contains_key(address)
                || tx.contacts.contains_key(address)
                // On a receipt, the payer's change and other recipients
                // are unrelated. hw names any relevant contacts above.
                || (tx.direction != "incoming" && tx.other_outputs.contains_key(address))
        }
        // The directory counts address tags as well. Those tags do not
        // categorize a transaction for the register's Untagged filter.
        Match::Tag(tag, _) => {
            tag_names(tx).any(|name| name == tag)
                || tx.address_tags.values().flatten().any(|t| t.name == *tag)
        }
    }
}

fn directory_label(scope: Option<&Match>) -> gtk::Label {
    let caption = wrapped("", "ledger-muted");
    match scope {
        Some(Match::Contact(address)) => {
            let text = format!("Contact address · {address}");
            caption.set_text(&text);
            caption.set_tooltip_text(Some(&text));
        }
        Some(Match::Tag(name, color)) => {
            let name = tag::name(name, color.as_deref());
            let text = format!("Transaction, contact or wallet address tag · {name}");
            caption.set_markup(&text);
            caption.set_tooltip_markup(Some(&text));
        }
        None => {}
    }
    caption.set_lines(2);
    caption.set_ellipsize(gtk::pango::EllipsizeMode::End);
    caption
}

fn search_text(tx: &Transaction) -> String {
    let mut fields = vec![record::description(tx), record::direction(tx)];
    fields.extend(tx.txid.as_deref());
    fields.extend(
        tx.pending
            .as_ref()
            .map(|pending| pending.nosighash.as_str()),
    );
    fields.extend(tag_names(tx));
    fields.extend(tx.contacts.values().map(|c| c.label.as_str()));
    fields.join("\n").to_lowercase()
}

pub(super) struct Controls {
    pub search: gtk::SearchEntry,
    pub kinds: adw::ToggleGroup,
    pub tags: gtk::DropDown,
    pub clear: gtk::Button,
    tag_colors: tag::Colors,
    directory: RefCell<Option<Match>>,
    directory_label: gtk::Label,
}

impl Controls {
    pub fn new(rows: &[Transaction], previous: Option<&Self>, initial: Option<&Match>) -> Rc<Self> {
        let search = gtk::SearchEntry::builder()
            .placeholder_text("Search transactions")
            .max_width_chars(17)
            .tooltip_text(
                "Search descriptions, contacts, directions, identifiers and tags (Ctrl+F)",
            )
            .valign(gtk::Align::Center)
            .build();
        search.update_property(&[gtk::accessible::Property::Label("Search transactions")]);
        let kinds = adw::ToggleGroup::new();
        for (_, name) in KINDS {
            kinds.add(adw::Toggle::builder().name(name).label(name).build());
        }
        if let Some(old) = previous {
            search.set_text(&old.search.text());
            kinds.set_active(old.kinds.active());
        }
        let (tags, tag_colors) = tag_menu(rows, previous);
        let clear = gtk::Button::builder()
            .label("Clear")
            .tooltip_text("Clear search and filters")
            .css_classes(["flat", "ledger-clear"])
            .build();
        let mut directory = initial
            .cloned()
            .or_else(|| previous.and_then(|old| old.directory.borrow().clone()));
        if let Some(Match::Tag(name, color)) = &mut directory
            && let Some(tag) = rows
                .iter()
                .flat_map(|tx| activity::tags(tx).chain(tx.address_tags.values().flatten()))
                .find(|tag| tag.name == *name)
        {
            color.clone_from(&tag.color);
        }
        Rc::new(Self {
            search,
            kinds,
            tags,
            clear,
            tag_colors,
            directory_label: directory_label(directory.as_ref()),
            directory: RefCell::new(directory),
        })
    }

    fn kind(&self) -> Kind {
        KINDS
            .get(self.kinds.active() as usize)
            .map_or(Kind::All, |&(kind, _)| kind)
    }

    fn selected_tag(&self) -> Option<String> {
        if self.tags.selected() == 0 {
            return None;
        }
        self.tags
            .selected_item()
            .and_downcast::<gtk::StringObject>()
            .map(|s| s.string().to_string())
    }

    pub fn bar(&self) -> gtk::Box {
        let bar = adw::WrapBox::builder()
            .child_spacing(8)
            .line_spacing(6)
            .build();
        self.kinds.set_halign(gtk::Align::Start);
        self.kinds.set_hexpand(true);
        bar.append(&self.kinds);
        let options = gtk::Box::new(gtk::Orientation::Horizontal, 6);
        options.append(&self.tags);
        options.append(&self.clear);
        bar.append(&options);
        let filters = gtk::Box::new(gtk::Orientation::Vertical, 6);
        filters.add_css_class("ledger-filters");
        filters.append(&bar);
        filters.append(&self.directory_label);
        filters
    }

    fn apply(&self, filter: &gtk::CustomFilter, rows: Arc<[Transaction]>) {
        let query = Query {
            kind: self.kind(),
            tag: self.selected_tag(),
            words: self
                .search
                .text()
                .split_whitespace()
                .map(str::to_lowercase)
                .collect(),
            directory: self.directory.borrow().clone(),
        };
        self.directory_label.set_visible(query.directory.is_some());
        self.clear.set_sensitive(
            query.kind != Kind::All
                || query.tag.is_some()
                || query.directory.is_some()
                || !self.search.text().is_empty(),
        );
        filter.set_filter_func(move |item| {
            let row = item
                .downcast_ref::<glib::BoxedAnyObject>()
                .expect("ledger row")
                .borrow::<Row>();
            query.matches(&rows[row.index], &row.search)
        });
    }

    pub fn model(self: &Rc<Self>, rows: &Arc<[Transaction]>) -> gtk::FilterListModel {
        let source = indexed(rows, search_text);
        let filter = gtk::CustomFilter::default();
        self.apply(&filter, rows.clone());
        let model = gtk::FilterListModel::new(Some(source), Some(filter.clone()));
        self.connect(filter, rows.clone());
        model
    }

    fn connect(self: &Rc<Self>, filter: gtk::CustomFilter, rows: Arc<[Transaction]>) {
        // Enter or a filter change can precede GTK's delayed search-changed
        // signal. Apply the text immediately and skip the delayed duplicate.
        let applied = Rc::new(RefCell::new(self.search.text()));
        let last = applied.clone();
        let weak = Rc::downgrade(self);
        let update = move || {
            if let Some(controls) = weak.upgrade() {
                last.replace(controls.search.text());
                controls.apply(&filter, rows.clone());
            }
        };
        let search = update.clone();
        let apply_search = move |entry: &gtk::SearchEntry| {
            if *applied.borrow() != entry.text() {
                search();
            }
        };
        self.search.connect_search_changed(apply_search.clone());
        self.search.connect_activate(apply_search);

        // Selecting a tag and asking for untagged rows are mutually exclusive.
        let weak = Rc::downgrade(self);
        let kind = update.clone();
        self.kinds.connect_active_notify(move |_| {
            let Some(controls) = weak.upgrade() else {
                return;
            };
            if controls.kind() == Kind::Untagged && controls.tags.selected() != 0 {
                controls.tags.set_selected(0);
            } else {
                kind();
            }
        });
        let weak = Rc::downgrade(self);
        let tag = update.clone();
        self.tags.connect_selected_notify(move |tags| {
            let Some(controls) = weak.upgrade() else {
                return;
            };
            if tags.selected() != 0 && controls.kind() == Kind::Untagged {
                controls.kinds.set_active(0);
            } else {
                tag();
            }
        });
        let weak = Rc::downgrade(self);
        self.clear.connect_clicked(move |_| {
            if let Some(controls) = weak.upgrade() {
                let only_search_or_scope =
                    controls.kind() == Kind::All && controls.tags.selected() == 0;
                controls.directory.take();
                controls.search.set_text("");
                controls.kinds.set_active(0);
                controls.tags.set_selected(0);
                if only_search_or_scope {
                    update();
                }
                controls.search.grab_focus();
            }
        });
    }
}

fn tag_menu(rows: &[Transaction], previous: Option<&Controls>) -> (gtk::DropDown, tag::Colors) {
    let mut colors = BTreeMap::new();
    for tag in rows.iter().flat_map(activity::tags) {
        if !colors.contains_key(&tag.name) {
            colors.insert(tag.name.clone(), tag.color.clone());
        }
    }

    // Restore by name. A tag removed during refresh should yield no matches
    // until the user clears it, never silently widen the accounting scope.
    let selected = previous.and_then(Controls::selected_tag);
    if let Some((old, name)) = previous.zip(selected.as_ref()) {
        colors
            .entry(name.clone())
            .or_insert_with(|| old.tag_colors.get(name).cloned().flatten());
    }
    let options: Vec<_> = std::iter::once("Any tag")
        .chain(colors.keys().map(String::as_str))
        .collect();
    let menu = gtk::DropDown::from_strings(&options);
    menu.update_property(&[gtk::accessible::Property::Label(
        "Transaction or contact tag",
    )]);
    menu.set_tooltip_text(Some("Filter by transaction or contact tag"));
    menu.set_enable_search(options.len() > 10);
    if let Some(index) = options
        .iter()
        .position(|name| Some(*name) == selected.as_deref())
    {
        menu.set_selected(index as u32);
    }
    let colors = Rc::new(colors);
    tag::decorate(&menu, colors.clone(), 13);
    (menu, colors)
}

#[cfg(test)]
mod tests;

/// Combine dropdowns with a word search. Clear restores the first choice
/// in each dropdown without changing the source (such as the address chain).
pub(super) fn listing<T: 'static, const N: usize>(
    source: impl IsA<gio::ListModel>,
    rows: &Arc<[T]>,
    search: &gtk::SearchEntry,
    options: [&gtk::DropDown; N],
    matches: fn([u32; N], &T) -> bool,
) -> (gtk::FilterListModel, gtk::Button) {
    let clear = gtk::Button::with_label("Clear");
    clear.set_css_classes(&["flat", "ledger-clear"]);

    let filter = gtk::CustomFilter::default();
    let model = gtk::FilterListModel::new(Some(source), Some(filter.clone()));
    let rows = rows.clone();
    let choices = options.map(|choice| choice.downgrade());
    let update = glib::clone!(
        #[weak]
        search,
        #[weak]
        clear,
        move || {
            let modes = choices
                .each_ref()
                .map(|c| c.upgrade().map_or(0, |o| o.selected()));
            let words: Vec<_> = search
                .text()
                .split_whitespace()
                .map(str::to_lowercase)
                .collect();
            clear.set_sensitive(modes != [0; N] || !search.text().is_empty());
            let rows = rows.clone();
            filter.set_filter_func(move |item| {
                let row = item
                    .downcast_ref::<glib::BoxedAnyObject>()
                    .unwrap()
                    .borrow::<Row>();
                matches(modes, &rows[row.index])
                    && words.iter().all(|word| row.search.contains(word))
            });
        }
    );
    update();
    let refresh = update.clone();
    search.connect_changed(move |_| refresh());
    for option in options {
        let update = update.clone();
        option.connect_selected_notify(move |_| update());
    }
    let choices = options.map(Clone::clone);
    clear.connect_clicked(glib::clone!(
        #[weak]
        search,
        move |_| {
            for choice in &choices {
                choice.set_selected(0);
            }
            search.set_text("");
            search.grab_focus();
        }
    ));
    (model, clear)
}

pub(super) fn indexed<T>(rows: &[T], search_text: impl Fn(&T) -> String) -> gio::ListStore {
    let source = gio::ListStore::new::<glib::BoxedAnyObject>();
    let items: Vec<_> = rows
        .iter()
        .enumerate()
        .map(|(index, tx)| {
            glib::BoxedAnyObject::new(Row {
                index,
                search: search_text(tx),
            })
        })
        .collect();
    source.extend_from_slice(&items);
    source
}
