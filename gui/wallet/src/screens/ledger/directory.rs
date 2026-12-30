//! Database-wide contacts and tags share the ledger's selection,
//! keyboard controls and inspector, but never show portfolio totals.

use super::{
    Row, Sheet, Toolbar, edit_button, filters, footer, format, inspector, label, panes, table,
};
use crate::screens::edit::Inline;
use adw::prelude::*;
use gtk::{
    Orientation::{Horizontal, Vertical},
    glib,
};
use hw_client::{ContactEntry, Portfolio, TagUsage};
use std::{rc::Rc, sync::Arc};

pub struct Register<T> {
    sheet: Sheet,
    mode: gtk::DropDown,
    rows: Arc<[T]>,
    pub edits: Rc<Inline>,
    renamed: Option<T>,
}

impl Register<ContactEntry> {
    pub fn inspect(&self, position: u32) {
        self.sheet.inspect(position);
    }
}

impl Register<TagUsage> {
    // The tag name is the selection key. Change it only after hw confirms the rename.
    pub fn follow_rename(&mut self, from: &str, name: String) {
        if let Some(tag) = self.selected().filter(|tag| tag.name == from) {
            self.renamed = Some(TagUsage {
                name,
                ..tag.clone()
            });
        }
    }
}

impl<T> Register<T> {
    pub fn selected(&self) -> Option<&T> {
        let item = self
            .sheet
            .selection
            .selected_item()?
            .downcast::<glib::BoxedAnyObject>()
            .ok()?;
        Some(&self.rows[item.borrow::<Row>().index])
    }
}

pub trait Entry: Sized + 'static {
    const DETAILS: &'static str;
    const TITLE: &'static str;
    const NOUN: &'static str;
    const PLURAL: &'static str;
    const MODES: &'static [&'static str];
    const SEARCH: &'static str;
    const FOLDS: &'static [(i32, &'static [u32])];
    const CREATE: (&'static str, &'static str);

    fn same_record(&self, other: &Self) -> bool;
    fn search(&self) -> String;
    fn matches(mode: u32, row: &Self) -> bool;
    fn columns(table: &gtk::ColumnView, rows: &Arc<[Self]>);
    fn details(&self, portfolio: Option<&Portfolio>, edits: &Rc<Inline>) -> inspector::Details;
}

pub fn view<T: Entry>(
    rows: Arc<[T]>,
    portfolio: Option<&Portfolio>,
    previous: Option<Register<T>>,
) -> (gtk::Widget, Register<T>) {
    let hint = format!("Search {}", T::PLURAL);
    let search = gtk::SearchEntry::builder()
        .placeholder_text(&hint)
        .max_width_chars(19)
        .valign(gtk::Align::Center)
        .tooltip_text(T::SEARCH)
        .build();
    search.update_property(&[gtk::accessible::Property::Label(&hint)]);
    let mode = gtk::DropDown::from_strings(T::MODES);
    mode.update_property(&[gtk::accessible::Property::Label(T::TITLE)]);
    if let Some(old) = &previous {
        search.set_text(&old.sheet.search.text());
        mode.set_selected(old.mode.selected());
    }
    let toolbar = Toolbar::listing(
        T::NOUN,
        &label(T::TITLE, "ledger-title"),
        "All wallets and portfolios",
        &search,
    );
    let (model, clear) = filters::listing(
        filters::indexed(&rows, T::search),
        &rows,
        &search,
        [&mode],
        |[mode], row| T::matches(mode, row),
    );
    let selection = gtk::SingleSelection::new(Some(model.clone()));
    let mut restored = false;
    if let Some(old) = previous
        .as_ref()
        .and_then(|list| list.renamed.as_ref().or_else(|| list.selected()))
        && let Some(pos) =
            (0..model.n_items()).find(|&i| rows[table::row_index(&model, i)].same_record(old))
    {
        selection.set_selected(pos);
        restored = true;
    }
    let table = table::new_table(&selection);
    T::columns(&table, &rows);
    let portfolio = portfolio.cloned();
    let edits = Rc::new(Inline::default());
    let inspector = inspector::selected(
        &selection,
        rows.clone(),
        &toolbar.close,
        (T::DETAILS, "Select a row to see its details."),
        {
            let edits = edits.clone();
            move |row| row.details(portfolio.as_ref(), &edits)
        },
    );
    let bar = gtk::Box::new(Horizontal, 8);
    bar.add_css_class("ledger-filters");
    bar.append(&mode);
    bar.append(&clear);
    let (title, edit) = T::CREATE;
    let create = edit_button(title, edit);
    create.set_hexpand(true);
    create.set_halign(gtk::Align::End);
    bar.append(&create);
    let content = gtk::Box::new(Vertical, 0);
    content.append(&toolbar.bar);
    content.append(&bar);
    content.append(&table::listing(
        &table,
        &model,
        (
            &format!("No {}", T::PLURAL),
            &format!("No matching {}", T::PLURAL),
        ),
        T::FOLDS,
    ));
    content.append(&footer::counts(&model, (T::NOUN, T::PLURAL)));
    let old = previous.as_ref().map(|p| &p.sheet);
    let (view, panes) = panes(
        &content,
        &inspector,
        !rows.is_empty() && old.is_none_or(Sheet::show_details),
    );
    let sheet = Sheet {
        panes,
        table,
        selection,
        search,
        focus: toolbar.close.clone().upcast(),
    };
    sheet.connect(&toolbar, old, Some(&edits));
    if restored && let Some(old) = old {
        sheet.reopen(old);
    }
    (
        view.upcast(),
        Register {
            sheet,
            mode,
            rows,
            edits,
            renamed: None,
        },
    )
}

fn text(label: &gtk::Label, value: &str) {
    label.set_text(value);
    label.set_tooltip_text(Some(value));
}

impl Entry for ContactEntry {
    const TITLE: &'static str = "Contacts";
    const DETAILS: &'static str = "Contact details";
    const NOUN: &'static str = "contact";
    const PLURAL: &'static str = "contacts";
    const MODES: &'static [&'static str] =
        &["All contacts", "Tagged", "Untagged", "Held by a wallet"];
    const SEARCH: &'static str = "Search labels, addresses, networks and tags (Ctrl+F)";
    const FOLDS: &'static [(i32, &'static [u32])] = &[(620, &[2])];
    const CREATE: (&'static str, &'static str) = ("New contact", "new-contact");

    fn same_record(&self, other: &Self) -> bool {
        self.network == other.network && self.address == other.address
    }

    fn search(&self) -> String {
        let mut fields = vec![
            self.label.as_str(),
            &self.address,
            &self.network,
            format::network_name(&self.network),
        ];
        fields.extend(self.tags.iter().map(|t| t.name.as_str()));
        fields.join("\n").to_lowercase()
    }

    fn matches(mode: u32, row: &Self) -> bool {
        match mode {
            1 => !row.tags.is_empty(),
            2 => row.tags.is_empty(),
            3 => row.own_address.is_some(),
            _ => true,
        }
    }

    fn columns(table: &gtk::ColumnView, rows: &Arc<[Self]>) {
        use table::column;
        column(table, rows, "Name", None, "heading", false, |l, c| {
            text(l, if c.label.is_empty() { "—" } else { &c.label })
        });
        column(
            table,
            rows,
            "Address",
            Some(175),
            "ledger-identifier",
            false,
            |l, c| {
                l.set_ellipsize(gtk::pango::EllipsizeMode::Middle);
                text(l, &c.address);
            },
        );
        column(
            table,
            rows,
            "Tags",
            Some(142),
            "ledger-tags",
            false,
            |l, c| super::tag::list(l, &c.tags),
        );
        column(
            table,
            rows,
            "Network",
            Some(143),
            "ledger-date",
            false,
            |l, c| text(l, format::network_name(&c.network)),
        );
    }

    fn details(&self, portfolio: Option<&Portfolio>, edits: &Rc<Inline>) -> inspector::Details {
        inspector::directory::contact(self, portfolio, edits)
    }
}

impl Entry for TagUsage {
    const TITLE: &'static str = "Tags";
    const DETAILS: &'static str = "Tag details";
    const NOUN: &'static str = "tag";
    const PLURAL: &'static str = "tags";
    const MODES: &'static [&'static str] = &["All tags", "Locks coins", "Unused"];
    const SEARCH: &'static str = "Search tag names and colours (Ctrl+F)";
    const FOLDS: &'static [(i32, &'static [u32])] = &[(630, &[2, 3])];
    const CREATE: (&'static str, &'static str) = ("Set up tag", "new-tag");

    fn same_record(&self, other: &Self) -> bool {
        self.name.eq_ignore_ascii_case(&other.name)
    }

    fn search(&self) -> String {
        format!(
            "{}\n{}",
            self.name,
            self.color.as_deref().unwrap_or_default()
        )
        .to_lowercase()
    }

    fn matches(mode: u32, row: &Self) -> bool {
        match mode {
            1 => row.locks_coins,
            2 => row.txs == 0 && row.addresses == 0 && row.contacts == 0,
            _ => true,
        }
    }

    fn columns(table: &gtk::ColumnView, rows: &Arc<[Self]>) {
        use table::column;
        table::widget_column(
            table,
            rows,
            "Tag",
            None,
            || super::tag::name_row("heading", Some(-1)),
            |row, tag| super::tag::bind_name(row, tag, true),
        );
        column(
            table,
            rows,
            "Locks coins",
            Some(118),
            "ledger-date",
            false,
            |l, t| l.set_text(if t.locks_coins { "Yes" } else { "No" }),
        );
        for (title, count) in [
            ("Addresses", (|t: &Self| t.addresses) as fn(&Self) -> u64),
            ("Contacts", |t| t.contacts),
            ("Transactions", |t| t.txs),
        ] {
            column(
                table,
                rows,
                title,
                Some(120),
                "ledger-number",
                true,
                move |l, t| text(l, &count(t).to_string()),
            );
        }
        table::align_amount_headers(table, 3);
    }

    fn details(&self, portfolio: Option<&Portfolio>, edits: &Rc<Inline>) -> inspector::Details {
        inspector::directory::tag(self, portfolio, edits)
    }
}

#[cfg(test)]
mod tests;
