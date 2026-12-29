//! Search tags directly in the inspector. The caller owns the pending write.

use crate::screens::{ledger::tag, wrapped};
use adw::prelude::*;
use gtk::{
    Orientation::{Horizontal, Vertical},
    glib,
};
use hw_client::{Tag, TagUsage, check_tag};
use std::{cell::RefCell, collections::BTreeMap, rc::Rc};

/// An inline entry and its list of existing tag names.
pub(crate) struct Suggestions {
    pub body: gtk::Box,
    pub entry: gtk::Entry,
    pub submit: gtk::Button,
    names: gtk::StringList,
    search: Rc<Search>,
}

enum Directory {
    Loading,
    Ready(BTreeMap<String, TagUsage>),
    Unavailable,
}

impl Directory {
    fn exact(&self, name: &str) -> Option<&TagUsage> {
        match self {
            Self::Ready(tags) => tags.get(name),
            _ => None,
        }
    }
}

struct Search {
    directory: Rc<RefCell<Directory>>,
    assigned: Vec<Tag>,
    address: bool,
    filter: gtk::StringFilter,
    matches: gtk::FilterListModel,
    scroll: gtk::ScrolledWindow,
    feedback: gtk::Label,
    submit: gtk::Button,
}

impl Suggestions {
    /// Keep entry available while the directory loads, so typing can start immediately.
    pub fn new(assigned: &[Tag], address: bool) -> Self {
        let entry = gtk::Entry::builder()
            .placeholder_text("Search or type a tag")
            .width_chars(5)
            .max_width_chars(12)
            .hexpand(true)
            .build();
        entry.update_property(&[gtk::accessible::Property::Label("Tag name")]);
        let submit = gtk::Button::with_label("Add");
        submit.add_css_class("suggested-action");
        let controls = gtk::Box::new(Horizontal, 0);
        controls.add_css_class("linked");
        controls.append(&entry);
        controls.append(&submit);

        let directory = Rc::new(RefCell::new(Directory::Loading));
        let names = gtk::StringList::new(&[]);
        let filter = gtk::StringFilter::builder()
            .expression(gtk::StringObject::this_expression("string"))
            .ignore_case(true)
            .match_mode(gtk::StringFilterMatchMode::Substring)
            .build();
        let matches = gtk::FilterListModel::new(Some(names.clone()), Some(filter.clone()));
        let list = choices(&matches, directory.clone(), address, &entry, &submit);
        let scroll = gtk::ScrolledWindow::builder()
            .hscrollbar_policy(gtk::PolicyType::Never)
            .propagate_natural_height(true)
            .max_content_height(164)
            .child(&list)
            .build();
        let feedback = wrapped("", "subtle");
        let body = gtk::Box::new(Vertical, 6);
        body.append(&controls);
        body.append(&scroll);
        body.append(&feedback);

        let search = Rc::new(Search {
            directory,
            assigned: assigned.to_vec(),
            address,
            filter,
            matches,
            scroll,
            feedback,
            submit: submit.clone(),
        });
        search.update(&entry);
        entry.connect_changed({
            let search = search.clone();
            move |entry| search.update(entry)
        });
        entry.connect_activate(glib::clone!(
            #[weak]
            submit,
            move |_| {
                if submit.is_sensitive() {
                    submit.emit_clicked();
                }
            }
        ));
        Self {
            body,
            entry,
            submit,
            names,
            search,
        }
    }

    /// Show unassigned tags and update the action for any name already typed.
    pub fn populate(&self, tags: &[TagUsage]) {
        let tags: BTreeMap<_, _> = tags
            .iter()
            .map(|tag| (tag.name.to_ascii_lowercase(), tag.clone()))
            .collect();
        let names: Vec<_> = tags
            .iter()
            .filter(|(name, _)| self.search.attached(name).is_none())
            .map(|(_, tag)| tag.name.clone())
            .collect();
        self.search.directory.replace(Directory::Ready(tags));
        self.names.splice(
            0,
            self.names.n_items(),
            &names.iter().map(String::as_str).collect::<Vec<_>>(),
        );
        if names.is_empty() {
            self.entry.set_placeholder_text(Some("Type a tag name"));
        }
        self.search.update(&self.entry);
    }

    /// Permit manual entry if the directory read fails.
    pub fn failed(&self) {
        self.search.directory.replace(Directory::Unavailable);
        self.entry.set_placeholder_text(Some("Type a tag name"));
        self.search.update(&self.entry);
    }
}

impl Search {
    fn attached(&self, name: &str) -> Option<&Tag> {
        self.assigned
            .iter()
            .find(|tag| tag.name.eq_ignore_ascii_case(name))
    }

    fn update(&self, entry: &gtk::Entry) {
        let name = entry.text().to_ascii_lowercase();
        self.filter.set_search((!name.is_empty()).then_some(&name));
        // Inside the inspector's own scroll area GTK otherwise allocates
        // only one row, even when several matches would fit.
        let count = self.matches.n_items().min(4) as i32;
        self.scroll.set_min_content_height(12 + 38 * count);
        self.scroll.set_visible(count > 0);

        let directory = self.directory.borrow();
        let existing = directory.exact(&name);
        let attached = self.attached(&name);
        let valid = check_tag(&name).is_ok();
        let loaded = matches!(*directory, Directory::Ready(_));
        let loading = matches!(*directory, Directory::Loading);
        let color = existing
            .map(|tag| tag.color.as_deref())
            .or_else(|| attached.map(|tag| tag.color.as_deref()));
        tag::entry_dot(entry, color.flatten());

        self.submit.set_label(
            if loaded && valid && existing.is_none() && attached.is_none() {
                "Create"
            } else {
                "Add"
            },
        );
        self.submit
            .set_sensitive(!loading && valid && attached.is_none());

        let feedback = if attached.is_some() {
            "This tag is already attached."
        } else if !name.is_empty() && !valid {
            "Start with a letter a–z or a digit. Use up to 32 letters, digits, dashes or underscores."
        } else if loading {
            "Loading tags…"
        } else if matches!(*directory, Directory::Unavailable) {
            if self.address {
                "Could not load tags. A locking tag can prevent spending coins at this address."
            } else {
                "Could not load tags. Type a tag name."
            }
        } else if self.address && existing.is_some_and(|tag| tag.locks_coins) {
            "This tag can prevent spending coins at this address, including in pending payments."
        } else {
            ""
        };
        self.feedback.set_text(feedback);
        self.feedback.set_visible(!feedback.is_empty());
    }
}

fn choices(
    matches: &gtk::FilterListModel,
    directory: Rc<RefCell<Directory>>,
    address: bool,
    entry: &gtk::Entry,
    submit: &gtk::Button,
) -> gtk::ListView {
    let render_directory = directory.clone();
    let factory = gtk::SignalListItemFactory::new();
    factory.connect_setup(|_, object| {
        let item = object.downcast_ref::<gtk::ListItem>().expect("tag item");
        item.set_child(Some(&tag::name_row("tag-name", Some(26))));
    });
    factory.connect_bind(move |_, object| {
        let item = object.downcast_ref::<gtk::ListItem>().expect("tag item");
        let row = item.child().and_downcast::<gtk::Box>().expect("tag row");
        let name = item
            .item()
            .and_downcast::<gtk::StringObject>()
            .expect("tag name")
            .string();
        let directory = render_directory.borrow();
        let tag = directory
            .exact(&name.to_ascii_lowercase())
            .expect("listed tag");
        tag::bind_name(&row, tag, address);
    });
    let selection = gtk::NoSelection::new(Some(matches.clone()));
    let list = gtk::ListView::new(Some(selection), Some(factory));
    list.add_css_class("navigation-sidebar");
    list.set_single_click_activate(true);
    list.connect_activate(glib::clone!(
        #[weak]
        entry,
        #[weak]
        submit,
        #[weak]
        matches,
        move |_, position| {
            let Some(item) = matches.item(position).and_downcast::<gtk::StringObject>() else {
                return;
            };
            let name = item.string();
            let locking = address
                && directory
                    .borrow()
                    .exact(&name.to_ascii_lowercase())
                    .is_some_and(|tag| tag.locks_coins);
            entry.set_text(&name);
            if locking {
                entry.grab_focus();
            } else if submit.is_sensitive() {
                submit.emit_clicked();
            }
        }
    ));
    list
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_support::{contacts, labels, tags, widgets};
    use std::cell::Cell;

    // A tag typed during loading becomes an existing, coloured choice when the directory arrives.
    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn an_exact_tag_typed_during_loading_gains_its_colour() {
        let mut directory = tags();
        directory[0].color = Some("green".into());
        let editor = Suggestions::new(&[], false);
        editor.entry.set_text("SALES");
        assert!(!editor.submit.is_sensitive());

        editor.populate(&directory);
        assert!(editor.submit.is_sensitive());
        assert_eq!(editor.submit.label().as_deref(), Some("Add"));
        assert!(
            editor
                .entry
                .icon_paintable(gtk::EntryIconPosition::Primary)
                .is_some()
        );
    }

    // An attached tag should be absent from suggestions and cannot be added again with different case.
    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn a_differently_capitalized_attached_tag_is_still_a_duplicate() {
        let editor = Suggestions::new(&contacts()[0].tags, false);
        editor.populate(&tags());
        let list = &widgets::<gtk::ListView>(&editor.body)[0];
        let model = list.model().unwrap();
        assert_eq!(model.n_items(), 1);
        assert_eq!(
            model
                .item(0)
                .and_downcast::<gtk::StringObject>()
                .unwrap()
                .string(),
            "sales"
        );

        editor.entry.set_text("UTILITIES");
        assert!(!editor.submit.is_sensitive());
        assert!(
            labels(&editor.body)
                .iter()
                .any(|label| label == "This tag is already attached.")
        );
    }

    // Activating a case-insensitive substring match submits its full tag name once.
    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn selecting_a_match_submits_its_exact_name() {
        let editor = Suggestions::new(&[], false);
        editor.populate(&tags());
        let list = &widgets::<gtk::ListView>(&editor.body)[0];
        let clicks = Rc::new(Cell::new(0));
        editor.submit.connect_clicked({
            let clicks = clicks.clone();
            move |_| clicks.set(clicks.get() + 1)
        });

        editor.entry.set_text("ALE");
        assert_eq!(list.model().unwrap().n_items(), 1);
        assert_eq!(editor.submit.label().as_deref(), Some("Create"));
        assert!(list.is_single_click_activate());
        list.emit_by_name::<()>("activate", &[&0u32]);
        assert_eq!(editor.entry.text(), "sales");
        assert_eq!(clicks.get(), 1);
    }

    // Only address suggestions should show a lock after the name, with the explanation on hover.
    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn a_locking_suggestion_keeps_the_tag_name_first_and_the_warning_in_its_tooltip() {
        let mut directory = tags();
        directory[0].locks_coins = true;
        for address in [true, false] {
            let editor = Suggestions::new(&[], address);
            editor.populate(&directory);
            let window = adw::Window::builder()
                .content(&editor.body)
                .default_width(320)
                .build();
            window.present();
            gtk::test_widget_wait_for_draw(&window);
            let name = widgets::<gtk::Label>(&editor.body)
                .into_iter()
                .find(|l| l.text() == "sales")
                .unwrap();
            let lock = name.next_sibling().and_downcast::<gtk::Image>().unwrap();
            assert_eq!(lock.is_mapped(), address);
            assert_eq!(
                name.parent().unwrap().tooltip_text().as_deref(),
                Some(if address {
                    "sales · Locks coins"
                } else {
                    "sales"
                })
            );
            window.close();
        }
    }

    // Selecting a locking address tag should warn and wait for an explicit Add action.
    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn a_locking_address_tag_requires_an_explicit_add() {
        let mut directory = tags();
        directory[0].locks_coins = true;
        let editor = Suggestions::new(&[], true);
        editor.populate(&directory);
        let list = &widgets::<gtk::ListView>(&editor.body)[0];
        let clicks = Rc::new(Cell::new(0));
        editor.submit.connect_clicked({
            let clicks = clicks.clone();
            move |_| clicks.set(clicks.get() + 1)
        });

        list.emit_by_name::<()>("activate", &[&0u32]);
        assert_eq!(editor.entry.text(), "sales");
        assert_eq!(clicks.get(), 0);
        assert!(labels(&editor.body).iter().any(|label| label == "This tag can prevent spending coins at this address, including in pending payments."));
        assert_eq!(editor.submit.label().as_deref(), Some("Add"));
        editor.entry.emit_by_name::<()>("activate", &[]);
        assert_eq!(clicks.get(), 1);
    }

    // An unavailable directory should still let the user submit a valid tag name.
    #[gtk::test]
    #[ignore = "requires an isolated display"]
    fn a_failed_directory_read_still_allows_manual_entry() {
        crate::test_support::init();
        let editor = Suggestions::new(&[], false);
        editor.entry.set_text("vendor");
        editor.failed();
        assert!(editor.submit.is_sensitive());
        assert_eq!(editor.submit.label().as_deref(), Some("Add"));
        assert!(
            labels(&editor.body)
                .iter()
                .any(|label| label == "Could not load tags. Type a tag name.")
        );
    }
}
