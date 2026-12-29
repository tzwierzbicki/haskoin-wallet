//! Use the same colour key in the ledger and tag editor. An inline marker
//! lets GTK ellipsize a row with several tags as a single line.

use crate::state::activity;
use adw::prelude::*;
use gtk::glib;
use hw_client::{Tag, TagUsage, Transaction};
use std::{
    collections::{BTreeMap, HashSet},
    rc::Rc,
};

fn ink(color: Option<&str>) -> Option<&'static str> {
    Some(match color? {
        "red" => "#d65054",
        "green" => "#23955d",
        "yellow" => "#dd9c18",
        "blue" => "#4784da",
        "magenta" => "#bf509d",
        "cyan" => "#07a8bd",
        _ => return None,
    })
}

fn marker(color: Option<&str>) -> Option<String> {
    let ink = ink(color)?;
    Some(format!(r#"<span foreground="{ink}">●</span>"#))
}

fn circle(color: Option<&str>, size: f32, padding: f32) -> Option<gtk::gdk::Paintable> {
    let ink = gtk::gdk::RGBA::parse(ink(color)?).ok()?;
    let bounds = gtk::graphene::Rect::new(padding, padding, size, size);
    let snapshot = gtk::Snapshot::new();
    snapshot.push_rounded_clip(&gtk::gsk::RoundedRect::from_rect(bounds, size / 2.));
    snapshot.append_color(&ink, &bounds);
    snapshot.pop();
    let side = size + 2. * padding;
    snapshot.to_paintable(Some(&gtk::graphene::Size::new(side, side)))
}

// Keep the dot centred with the chip's controls regardless of the font's bullet baseline.
pub(in crate::screens) fn chip(tag: &Tag) -> gtk::Box {
    let chip = gtk::Box::new(gtk::Orientation::Horizontal, 4);
    chip.add_css_class("inspector-tag");
    if let Some(dot) = circle(tag.color.as_deref(), 10., 0.) {
        let marker = gtk::Image::from_paintable(Some(&dot));
        marker.set_pixel_size(10);
        marker.set_valign(gtk::Align::Center);
        chip.append(&marker);
    }
    chip.append(&crate::screens::wrapped(&tag.name, "tag-name"));
    chip
}

// An entry's text must stay editable and copyable without the colour marker.
pub(in crate::screens) fn entry_dot(entry: &gtk::Entry, color: Option<&str>) {
    let icon = circle(color, 12., 2.);
    let position = gtk::EntryIconPosition::Primary;
    if icon.is_none() && entry.icon_paintable(position).is_none() {
        return;
    }
    entry.add_css_class("tag-entry");
    entry.set_icon_from_paintable(position, icon.as_ref());
    entry.set_icon_activatable(position, false);
    entry.set_icon_tooltip_text(position, color);
}

pub(in crate::screens) fn dot(color: Option<&str>) -> Option<gtk::Label> {
    let markup = marker(color)?;
    let dot = gtk::Label::new(None);
    dot.set_markup(&markup);
    Some(dot)
}

pub(in crate::screens) fn name(text: &str, color: Option<&str>) -> String {
    let text = glib::markup_escape_text(text);
    match marker(color) {
        Some(dot) => format!("{dot} {text}"),
        None => text.into(),
    }
}

pub(in crate::screens) type Colors = Rc<BTreeMap<String, Option<String>>>;

pub(in crate::screens) fn decorate(menu: &gtk::DropDown, colors: Colors, max_chars: i32) {
    menu.set_expression(Some(gtk::StringObject::this_expression("string")));
    menu.set_search_match_mode(gtk::StringFilterMatchMode::Substring);
    menu.set_factory(Some(&string_factory(None, colors.clone(), max_chars)));
    menu.set_list_factory(Some(&string_factory(Some(menu), colors, 36)));
}

pub(in crate::screens) fn string_factory(
    menu: Option<&gtk::DropDown>,
    colors: Colors,
    max_chars: i32,
) -> gtk::SignalListItemFactory {
    factory(menu.map(|m| m.upcast_ref()), max_chars, move |item| {
        let key = item
            .downcast_ref::<gtk::StringObject>()
            .expect("tag name")
            .string();
        name(&key, colors.get(key.as_str()).and_then(Option::as_deref))
    })
}

// Search uses the original model, never the markup. Filtered popup positions
// can change, so check the selected object instead of comparing positions.
pub(in crate::screens) fn factory(
    menu: Option<&glib::Object>,
    max_chars: i32,
    render: impl Fn(&glib::Object) -> String + 'static,
) -> gtk::SignalListItemFactory {
    let menu = menu.map(|m| m.downgrade());
    let factory = gtk::SignalListItemFactory::new();
    factory.connect_bind(move |_, object| {
        let item = object.downcast_ref::<gtk::ListItem>().expect("tag item");
        let option = item.item().expect("tag option");
        let text = render(&option);
        let label = gtk::Label::builder()
            .ellipsize(gtk::pango::EllipsizeMode::End)
            .max_width_chars(max_chars)
            .xalign(0.)
            .build();
        label.set_markup(&text);
        label.set_tooltip_markup(Some(&text));
        if let Some(menu) = menu.as_ref().and_then(|weak| weak.upgrade()) {
            let row = gtk::Box::new(gtk::Orientation::Horizontal, 10);
            row.append(&label);
            let check = gtk::Image::from_icon_name("object-select-symbolic");
            check.set_hexpand(true);
            check.set_halign(gtk::Align::End);
            let option = glib::SendWeakRef::from(option.downgrade());
            menu.bind_property("selected-item", &check, "visible")
                .transform_to(move |_, selected: Option<glib::Object>| {
                    Some(selected == option.upgrade())
                })
                .sync_create()
                .build();
            row.append(&check);
            item.set_child(Some(&row));
        } else {
            item.set_child(Some(&label));
        }
    });
    factory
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
