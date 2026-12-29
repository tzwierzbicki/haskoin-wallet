//! Use the same colour key in the ledger and tag editor. An inline marker
//! lets GTK ellipsize a row with several tags as a single line.

use crate::state::activity;
use adw::prelude::*;
use gtk::glib;
use hw_client::{Tag, TagUsage, Transaction};
use std::collections::HashSet;

fn marker(color: Option<&str>) -> Option<String> {
    let ink = match color? {
        "red" => "#d65054",
        "green" => "#23955d",
        "yellow" => "#dd9c18",
        "blue" => "#4784da",
        "magenta" => "#bf509d",
        "cyan" => "#07a8bd",
        _ => return None,
    };
    Some(format!(r#"<span foreground="{ink}">●</span>"#))
}

pub(in crate::screens) fn dot(color: Option<&str>) -> Option<gtk::Label> {
    let markup = marker(color)?;
    let dot = gtk::Label::new(None);
    dot.set_markup(&markup);
    Some(dot)
}

fn name(text: &str, color: Option<&str>) -> String {
    let text = glib::markup_escape_text(text);
    match marker(color) {
        Some(dot) => format!("{dot} {text}"),
        None => text.into(),
    }
}

pub(super) fn directory(label: &gtk::Label, tag: &TagUsage) {
    let text = name(&tag.name, tag.color.as_deref());
    label.set_markup(&text);
    label.set_tooltip_markup(Some(&text));
}

pub(super) fn list(label: &gtk::Label, tags: &[Tag]) {
    show(label, tags.iter(), false);
}

pub(super) fn transaction(label: &gtk::Label, tx: &Transaction) {
    // A tag can appear both on the payment and on several contacts.
    let mut seen = HashSet::new();
    let tags = activity::tags(tx).filter(|tag| seen.insert(tag.name.as_str()));
    show(label, tags, true);
}

fn show<'a>(label: &gtk::Label, tags: impl Iterator<Item = &'a Tag>, compact: bool) {
    let names: Vec<_> = tags.map(|t| name(&t.name, t.color.as_deref())).collect();
    let full = names.join(", ");
    label.set_tooltip_markup((!names.is_empty()).then_some(&full));
    match names.as_slice() {
        [] => label.set_text("—"),
        [first, more @ ..] if compact && !more.is_empty() => {
            label.set_markup(&format!("{first} +{}", more.len()));
        }
        _ => label.set_markup(&full),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_support::{contacts, ledger_rows, tags};

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn a_directory_row_marks_the_colour_and_keeps_the_name_literal() {
        let mut rows = tags();
        rows[0].color = Some("green".into());
        rows[0].name = "sales <R&D>".into();
        let cell = gtk::Label::new(None);
        directory(&cell, &rows[0]);
        assert_eq!(cell.text(), "● sales <R&D>");
        assert!(cell.label().contains("#23955d"));
        directory(&cell, &rows[1]);
        assert_eq!(cell.label(), "utilities");
    }

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn a_reused_cell_loses_its_markers_and_tooltip_when_the_next_row_has_no_tags() {
        let mut rows = contacts();
        rows[0].tags[0].color = Some("yellow".into());
        let cell = gtk::Label::new(None);
        list(&cell, &rows[0].tags);
        assert_eq!(cell.text(), "● utilities");
        list(&cell, &[]);
        assert_eq!(cell.label(), "—");
        assert!(cell.tooltip_markup().is_none());
    }

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn a_contact_tag_on_the_payment_as_well_keeps_its_colour_and_appears_once() {
        let rows = ledger_rows();
        let mut tx = rows[1].clone();
        let contact = tx.contacts.values().next().unwrap();
        tx.tags = contact.tags.clone();
        let cell = gtk::Label::new(None);
        transaction(&cell, &tx);
        assert_eq!(cell.text(), "● vendor");
        assert!(cell.label().contains("#07a8bd"));
    }

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn the_tooltip_includes_the_colour_of_a_tag_hidden_by_the_count() {
        let rows = ledger_rows();
        let cell = gtk::Label::new(None);
        transaction(&cell, &rows[1]);
        assert_eq!(cell.text(), "repairs +1");
        assert_eq!(cell.tooltip_text().as_deref(), Some("repairs, ● vendor"));
        assert!(cell.tooltip_markup().unwrap().contains("#07a8bd"));
    }
}
