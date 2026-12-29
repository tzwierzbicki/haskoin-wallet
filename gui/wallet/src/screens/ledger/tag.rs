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
    let full = names(tags);
    label.set_tooltip_markup((!tags.is_empty()).then_some(&full));
    label.set_markup(if tags.is_empty() { "—" } else { &full });
}

fn names(tags: &[Tag]) -> String {
    tags.iter()
        .map(|tag| name(&tag.name, tag.color.as_deref()))
        .collect::<Vec<_>>()
        .join(", ")
}

// Keep every source in the tooltip even when they share a tag name.
fn transaction_tooltip(tx: &Transaction) -> String {
    let mut groups = Vec::new();
    if !tx.tags.is_empty() {
        groups.push(format!("<b>Transaction</b>\n{}", names(&tx.tags)));
    }
    for contact in tx.contacts.values().filter(|c| !c.tags.is_empty()) {
        let title = if contact.label.is_empty() {
            &contact.address
        } else {
            &contact.label
        };
        groups.push(format!(
            "<b>Contact · {}</b>\n{}",
            glib::markup_escape_text(title),
            names(&contact.tags)
        ));
    }
    groups.join("\n\n")
}

pub(super) fn transaction(label: &gtk::Label, tx: &Transaction) {
    let mut seen = HashSet::new();
    let mut tags = activity::tags(tx).filter(|tag| seen.insert(tag.name.as_str()));
    let Some(first) = tags.next() else {
        label.set_text("—");
        label.set_tooltip_markup(None);
        return;
    };
    let first = name(&first.name, first.color.as_deref());
    match tags.count() {
        0 => label.set_markup(&first),
        more => label.set_markup(&format!("{first} +{more}")),
    }
    label.set_tooltip_markup(Some(&transaction_tooltip(tx)));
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
    fn a_shared_tag_counts_once_but_appears_under_both_sources() {
        let rows = ledger_rows();
        let mut tx = rows[1].clone();
        let contact = tx.contacts.values().next().unwrap();
        tx.tags = contact.tags.clone();
        let cell = gtk::Label::new(None);
        transaction(&cell, &tx);
        assert_eq!(cell.text(), "● vendor");
        assert!(cell.label().contains("#07a8bd"));
        assert_eq!(
            cell.tooltip_text().as_deref(),
            Some("Transaction\n● vendor\n\nContact · Repair Workshop\n● vendor")
        );
    }

    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn the_tooltip_includes_the_colour_of_a_tag_hidden_by_the_count() {
        let rows = ledger_rows();
        let cell = gtk::Label::new(None);
        transaction(&cell, &rows[1]);
        assert_eq!(cell.text(), "repairs +1");
        assert_eq!(
            cell.tooltip_text().as_deref(),
            Some("Transaction\nrepairs\n\nContact · Repair Workshop\n● vendor")
        );
        assert!(cell.tooltip_markup().unwrap().contains("#07a8bd"));
    }

    // Each tagged contact should be identifiable even without a name.
    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn contact_only_tags_show_each_name_or_address_and_preserve_literal_text() {
        let mut tx = ledger_rows()[1].clone();
        tx.tags.clear();
        let contact = tx.contacts.values_mut().next().unwrap();
        contact.label = "Parts <R&D>".into();
        let mut other = contact.clone();
        other.address = "1BoatSLRHtKNngkdXEeobR76b53LETtpyT".into();
        other.label.clear();
        tx.contacts.insert(other.address.clone(), other);
        let cell = gtk::Label::new(None);
        transaction(&cell, &tx);
        assert_eq!(cell.text(), "● vendor");
        assert_eq!(
            cell.tooltip_text().as_deref(),
            Some(
                "Contact · 1BoatSLRHtKNngkdXEeobR76b53LETtpyT\n● vendor\n\nContact · Parts <R&D>\n● vendor"
            )
        );
    }

    // A tag on the change address alone should leave the cell empty.
    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn a_reused_transaction_cell_clears_the_tooltip_for_address_tags_alone() {
        let mut tx = ledger_rows()[1].clone();
        let cell = gtk::Label::new(None);
        transaction(&cell, &tx);
        tx.tags.clear();
        tx.contacts.clear();
        transaction(&cell, &tx);
        assert_eq!(cell.text(), "—");
        assert!(cell.tooltip_markup().is_none());
    }
}
