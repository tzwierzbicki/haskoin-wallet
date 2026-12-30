//! Use the same colour key in the ledger and tag editor. Each Tags column
//! previews one tag and keeps the full list in its tooltip.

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

pub(in crate::screens) fn swatch(color: Option<&str>) -> gtk::Image {
    let marker = gtk::Image::builder()
        .pixel_size(16)
        .halign(gtk::Align::Center)
        .valign(gtk::Align::Center)
        .build();
    if let Some(dot) = circle(color, 16., 0.) {
        marker.set_paintable(Some(&dot));
    } else {
        marker.add_css_class("no-colour");
    }
    marker
}

// Centre the dot with the controls independently of the font's bullet baseline.
fn marker_image() -> gtk::Image {
    gtk::Image::builder()
        .pixel_size(10)
        .valign(gtk::Align::Center)
        .build()
}

pub(in crate::screens) fn chip(tag: &Tag) -> gtk::Box {
    let chip = gtk::Box::new(gtk::Orientation::Horizontal, 4);
    chip.add_css_class("inspector-tag");
    if let Some(dot) = circle(tag.color.as_deref(), 10., 0.) {
        let marker = marker_image();
        marker.set_paintable(Some(&dot));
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

pub(in crate::screens) fn lock_icon(visible: bool) -> gtk::Image {
    let lock = gtk::Image::builder()
        .icon_name("changes-prevent-symbolic")
        .pixel_size(13)
        .valign(gtk::Align::Center)
        .tooltip_text("Locks coins")
        .visible(visible)
        .build();
    lock.update_property(&[gtk::accessible::Property::Label("Locks coins")]);
    lock
}

// Only the name can shrink. Even a long tag keeps the lock next to its text.
pub(in crate::screens) fn name_row(class: &str, max_chars: Option<i32>) -> gtk::Box {
    let row = gtk::Box::new(gtk::Orientation::Horizontal, 4);
    let label = if let Some(max_chars) = max_chars {
        gtk::Label::builder()
            .css_classes([class])
            .ellipsize(gtk::pango::EllipsizeMode::End)
            .max_width_chars(max_chars)
            .xalign(0.)
            .build()
    } else {
        crate::screens::wrapped("", class)
    };
    row.append(&marker_image());
    row.append(&label);
    row.append(&lock_icon(false));
    row
}

pub(in crate::screens) fn bind_name(row: &gtk::Box, tag: &TagUsage, address_lock: bool) {
    let dot = row
        .first_child()
        .and_downcast::<gtk::Image>()
        .expect("tag colour");
    let label = dot
        .next_sibling()
        .and_downcast::<gtk::Label>()
        .expect("tag name");
    let lock = row.last_child().expect("tag lock");
    let color = tag.color.as_deref();
    let marker = circle(color, 10., 0.);
    dot.set_paintable(marker.as_ref());
    dot.set_visible(marker.is_some());
    label.set_text(&tag.name);
    let locked = address_lock && tag.locks_coins;
    lock.set_visible(locked);
    let text = name(&tag.name, color);
    let tooltip = if locked {
        format!("{text} · Locks coins")
    } else {
        text
    };
    row.set_tooltip_markup(Some(&tooltip));
}

pub(super) fn list(label: &gtk::Label, tags: &[Tag]) {
    summary(label, tags.iter(), || names(tags));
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
    summary(label, activity::tags(tx), || transaction_tooltip(tx));
}

fn summary<'a>(
    label: &gtk::Label,
    tags: impl Iterator<Item = &'a Tag>,
    tooltip: impl FnOnce() -> String,
) {
    let mut seen = HashSet::new();
    let mut tags = tags.filter(|tag| seen.insert(tag.name.as_str()));
    let Some(first) = tags.next() else {
        label.set_text("—");
        label.set_tooltip_markup(None);
        return;
    };
    let first = name(&first.name, first.color.as_deref());
    let more = tags.count();
    if more == 0 {
        label.set_ellipsize(gtk::pango::EllipsizeMode::End);
        label.set_markup(&first);
    } else {
        // Shorten long names between the colour marker and the count.
        label.set_ellipsize(gtk::pango::EllipsizeMode::Middle);
        label.set_markup(&format!("{first} +{more}"));
    }
    label.set_tooltip_markup(Some(&tooltip()));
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
        let row = name_row("heading", Some(-1));
        let dot = row.first_child().and_downcast::<gtk::Image>().unwrap();
        let cell = dot.next_sibling().and_downcast::<gtk::Label>().unwrap();
        bind_name(&row, &rows[0], true);
        assert!(dot.is_visible() && dot.paintable().is_some());
        assert_eq!(cell.text(), "sales <R&D>");
        assert_eq!(row.tooltip_text().as_deref(), Some("● sales <R&D>"));
        assert!(row.tooltip_markup().unwrap().contains("#23955d"));
        bind_name(&row, &rows[1], true);
        assert!(!dot.is_visible());
        assert_eq!(cell.label(), "utilities");
    }

    // Reusing a locking tag's row for an ordinary tag should clear its icon and warning.
    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn a_reused_tag_row_only_shows_the_current_lock() {
        let mut tags = tags();
        tags[0].locks_coins = true;
        tags[0].color = Some("red".into());
        let row = name_row("heading", Some(-1));
        bind_name(&row, &tags[0], true);
        let lock = row.last_child().and_downcast::<gtk::Image>().unwrap();
        assert_eq!(
            lock.icon_name().as_deref(),
            Some("changes-prevent-symbolic")
        );
        assert!(lock.is_visible());
        assert_eq!(row.tooltip_text().as_deref(), Some("● sales · Locks coins"));
        bind_name(&row, &tags[1], true);
        assert!(!lock.is_visible());
        assert_eq!(row.tooltip_text().as_deref(), Some("utilities"));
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
    fn a_contact_shows_one_tag_and_a_count_with_every_tag_on_hover() {
        let mut rows = contacts();
        let tags = &mut rows[0].tags;
        tags[0].color = Some("blue".into());
        tags.push(Tag {
            name: "Parts <R&D>".into(),
            color: Some("green".into()),
        });
        tags.push(Tag {
            name: "sales".into(),
            color: None,
        });
        let cell = gtk::Label::new(None);
        list(&cell, tags);
        assert_eq!(cell.text(), "● utilities +2");
        assert_eq!(
            cell.tooltip_text().as_deref(),
            Some("● utilities, ● Parts <R&D>, sales")
        );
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
