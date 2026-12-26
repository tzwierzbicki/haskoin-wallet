//! A table: a `gtk::ColumnView` of Rust values, one row each, with thin
//! lines between the rows and none between the columns. Text is aligned
//! at the left, figures at the right, and so are their column titles.
//! Columns do not sort: the rows keep the order they are given in.

use std::cell::RefCell;
use std::marker::PhantomData;
use std::rc::Rc;

use adw::prelude::*;
use gtk::{gio, glib};

use crate::format;
use crate::model::Unit;

/// How wide a column is
#[derive(Clone, Copy)]
pub enum Width {
    Fixed(i32),
    /// The column takes the room the others leave
    Fill,
}

/// Where a column puts its content: text at the start, figures at the end
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Align {
    Start,
    End,
}

/// What a cell shows: a text or a figure in markup, its style, a square
/// or a dot before it, and a note in the caption size after it
#[derive(Clone, Debug, Default)]
pub struct Cell {
    text: String,
    markup: bool,
    classes: Vec<&'static str>,
    mark: Option<&'static str>,
    note: Option<(String, &'static str)>,
    tooltip: Option<String>,
}

impl Cell {
    /// Plain text
    pub fn text(text: impl Into<String>) -> Cell {
        Cell {
            text: text.into(),
            ..Cell::default()
        }
    }

    /// Nothing
    pub fn empty() -> Cell {
        Cell::default()
    }

    /// An amount, with its trailing zeros dimmed
    pub fn figure(sat: u64, unit: Unit) -> Cell {
        Cell {
            text: format::figure_markup(sat, unit),
            markup: true,
            classes: vec!["numeric"],
            ..Cell::default()
        }
    }

    /// A count, in digits of one width
    pub fn count(count: usize) -> Cell {
        Cell::text(count.to_string()).class("numeric")
    }

    /// Text in markup, made by the caller from escaped parts
    pub fn markup(markup: String) -> Cell {
        Cell {
            text: markup,
            markup: true,
            ..Cell::default()
        }
    }

    /// Add a class to the text
    pub fn class(mut self, class: &'static str) -> Cell {
        self.classes.push(class);
        self
    }

    /// Dim the text
    pub fn dim(self) -> Cell {
        self.class("dim-label")
    }

    /// An address, a txid or a path
    pub fn mono(self) -> Cell {
        self.class("monospace")
    }

    /// A square or a dot before the text; the class gives its shape and
    /// colour
    pub fn mark(mut self, class: &'static str) -> Cell {
        self.mark = Some(class);
        self
    }

    /// A note after the text, in the caption size, with its class
    pub fn note(mut self, text: impl Into<String>, class: &'static str) -> Cell {
        self.note = Some((text.into(), class));
        self
    }

    /// Explain the cell on hover
    pub fn tooltip(mut self, tooltip: impl Into<String>) -> Cell {
        self.tooltip = Some(tooltip.into());
        self
    }
}

/// A table of rows of type T
pub struct Table<T> {
    pub view: gtk::ColumnView,
    store: gio::ListStore,
    selection: Option<gtk::SingleSelection>,
    ends: RefCell<Vec<bool>>,
    row: PhantomData<T>,
}

impl<T: 'static> Table<T> {
    /// A table whose rows can be selected, one at a time, or not at all
    pub fn new(rows: Vec<T>, selectable: bool) -> Rc<Table<T>> {
        let store = gio::ListStore::new::<glib::BoxedAnyObject>();
        let (view, selection) = if selectable {
            let selection = gtk::SingleSelection::new(Some(store.clone()));
            (
                gtk::ColumnView::new(Some(selection.clone())),
                Some(selection),
            )
        } else {
            let model = gtk::NoSelection::new(Some(store.clone()));
            (gtk::ColumnView::new(Some(model)), None)
        };
        view.add_css_class("data-table");
        view.set_show_row_separators(true);
        view.set_reorderable(false);
        let table = Rc::new(Table {
            view,
            store,
            selection,
            ends: RefCell::new(Vec::new()),
            row: PhantomData,
        });
        table.set_rows(rows);
        table
    }

    /// Show other rows, as a filter keeps them
    pub fn set_rows(&self, rows: Vec<T>) {
        let items: Vec<glib::BoxedAnyObject> =
            rows.into_iter().map(glib::BoxedAnyObject::new).collect();
        self.store.splice(0, self.store.n_items(), &items);
    }

    /// The count of rows
    pub fn len(&self) -> u32 {
        self.store.n_items()
    }

    /// A column of text or figures
    pub fn column(
        &self,
        title: &str,
        width: Width,
        align: Align,
        fill: impl Fn(&T) -> Cell + 'static,
    ) -> gtk::ColumnViewColumn {
        self.custom_column(title, width, align, move || cell_widget(align), {
            move |widget: &gtk::Box, row: &T| show_cell(widget, &fill(row))
        })
    }

    /// A column of any widget: `setup` makes one for a row on screen,
    /// and `bind` shows a row in it
    pub fn custom_column<W: IsA<gtk::Widget>>(
        &self,
        title: &str,
        width: Width,
        align: Align,
        setup: impl Fn() -> W + 'static,
        bind: impl Fn(&W, &T) + 'static,
    ) -> gtk::ColumnViewColumn {
        let factory = gtk::SignalListItemFactory::new();
        factory.connect_setup(move |_, item| {
            if let Some(item) = item.downcast_ref::<gtk::ListItem>() {
                item.set_child(Some(&setup()));
            }
        });
        factory.connect_bind(move |_, item| {
            let Some(item) = item.downcast_ref::<gtk::ListItem>() else {
                return;
            };
            let (Some(widget), Some(row)) = (
                item.child().and_downcast::<W>(),
                item.item().and_downcast::<glib::BoxedAnyObject>(),
            ) else {
                return;
            };
            bind(&widget, &row.borrow::<T>());
        });
        let column = gtk::ColumnViewColumn::new(Some(title), Some(factory));
        match width {
            Width::Fixed(width) => column.set_fixed_width(width),
            Width::Fill => column.set_expand(true),
        }
        self.view.append_column(&column);
        self.ends.borrow_mut().push(align == Align::End);
        align_titles(&self.view, &self.ends.borrow());
        column
    }

    /// The row at a position of the table
    pub fn row_at<R>(&self, position: u32, read: impl FnOnce(&T) -> R) -> Option<R> {
        let item = self
            .store
            .item(position)
            .and_downcast::<glib::BoxedAnyObject>()?;
        Some(read(&item.borrow::<T>()))
    }

    /// Read the selected row, if any
    pub fn selected<R>(&self, read: impl FnOnce(&T) -> R) -> Option<R> {
        let item = self.selection.as_ref()?.selected_item()?;
        let item = item.downcast::<glib::BoxedAnyObject>().ok()?;
        Some(read(&item.borrow::<T>()))
    }

    /// Select the first row that matches, and scroll to it
    pub fn select_where(&self, matches: impl Fn(&T) -> bool) -> bool {
        let Some(selection) = &self.selection else {
            return false;
        };
        let found = (0..self.len()).find(|&i| self.row_at(i, &matches).unwrap_or(false));
        if let Some(position) = found {
            selection.set_selected(position);
            self.view
                .scroll_to(position, None, gtk::ListScrollFlags::FOCUS, None);
        }
        found.is_some()
    }

    /// Run `changed` when another row is selected
    pub fn connect_selected(&self, changed: impl Fn() + 'static) {
        if let Some(selection) = &self.selection {
            selection.connect_selected_notify(move |_| changed());
        }
    }

    /// Run `activated` on Enter or a double click on a row
    pub fn connect_activated(&self, activated: impl Fn() + 'static) {
        self.view.connect_activate(move |_, _| activated());
    }

    /// The table in a scrolled window that fills the room left
    pub fn scrolled(&self) -> gtk::ScrolledWindow {
        gtk::ScrolledWindow::builder()
            .child(&self.view)
            .hscrollbar_policy(gtk::PolicyType::Automatic)
            .vexpand(true)
            .build()
    }
}

/// A cell: the mark before the text and the note after it, each hidden
/// while a row has none, and the text. In a column of text the note
/// follows the text, so the text does not take the room left.
fn cell_widget(align: Align) -> gtk::Box {
    let mark = gtk::Box::new(gtk::Orientation::Horizontal, 0);
    mark.set_valign(gtk::Align::Center);
    mark.set_visible(false);
    let label = gtk::Label::new(None);
    label.set_ellipsize(gtk::pango::EllipsizeMode::End);
    label.set_hexpand(align == Align::End);
    label.set_xalign(if align == Align::End { 1.0 } else { 0.0 });
    tell_when_cut(&label);
    let note = gtk::Label::new(None);
    note.set_valign(gtk::Align::Baseline);
    label.set_valign(gtk::Align::Baseline);
    note.set_visible(false);
    let cell = gtk::Box::new(gtk::Orientation::Horizontal, 8);
    cell.append(&mark);
    cell.append(&label);
    cell.append(&note);
    cell
}

/// Give a label that ellipsizes its whole text as a tooltip, while its
/// text is cut. A tooltip of the cell around it shows otherwise.
fn tell_when_cut(label: &gtk::Label) {
    label.set_has_tooltip(true);
    label.connect_query_tooltip(|label, _, _, _, tooltip| {
        let cut = label.layout().is_ellipsized();
        if cut {
            tooltip.set_text(Some(&label.text()));
        }
        cut
    });
}

fn show_cell(widget: &gtk::Box, cell: &Cell) {
    let (Some(mark), Some(label), Some(note)) = (
        widget.first_child(),
        widget
            .first_child()
            .and_then(|m| m.next_sibling())
            .and_downcast::<gtk::Label>(),
        widget.last_child().and_downcast::<gtk::Label>(),
    ) else {
        return;
    };
    if cell.markup {
        label.set_markup(&cell.text);
    } else {
        label.set_text(&cell.text);
    }
    label.set_css_classes(&cell.classes);
    widget.set_tooltip_text(cell.tooltip.as_deref());
    mark.set_visible(cell.mark.is_some());
    if let Some(class) = cell.mark {
        mark.set_css_classes(&["mark", class]);
    }
    note.set_visible(cell.note.is_some());
    if let Some((text, class)) = &cell.note {
        note.set_text(text);
        note.set_css_classes(&["caption", class]);
    }
}

/// Align the title of each column of figures at the right, as its
/// figures are. GTK has no setting for it: the title is the label of a
/// button of the header, the first child of the view, one per column.
fn align_titles(view: &gtk::ColumnView, ends: &[bool]) {
    let Some(header) = view.first_child() else {
        return;
    };
    let mut title = header.first_child();
    for &end in ends {
        let Some(button) = title else {
            return;
        };
        let label = button
            .first_child()
            .and_then(|b| b.first_child())
            .and_downcast::<gtk::Label>();
        if let Some(label) = label {
            label.set_hexpand(true);
            label.set_xalign(if end { 1.0 } else { 0.0 });
        }
        title = button.next_sibling();
    }
}

/// A title that names a tag by its square of colour and its name
pub fn tag_cell(name: Option<&str>, class: Option<&'static str>, more: usize) -> Cell {
    let Some(name) = name else {
        return Cell::empty();
    };
    let text = if more > 0 {
        format!("{name} +{more}")
    } else {
        name.to_string()
    };
    Cell::text(text).mark(class.unwrap_or("tag-plain"))
}

/// The escape of a text for Pango markup
pub fn escape(text: &str) -> String {
    glib::markup_escape_text(text).to_string()
}

/// A table or a set of tabs in a bin that leaves out columns as it narrows. One breakpoint
/// applies at a time, the last that fits: each one, from the widest to the
/// narrowest, leaves out the columns of the wider ones too.
pub fn responsive(
    content: &impl IsA<gtk::Widget>,
    leaving: &[(i32, gtk::ColumnViewColumn)],
) -> adw::BreakpointBin {
    let bin = adw::BreakpointBin::builder()
        .width_request(600)
        .height_request(300)
        .child(content)
        .build();
    let mut widths: Vec<i32> = leaving.iter().map(|(width, _)| *width).collect();
    widths.sort_unstable_by(|a, b| b.cmp(a));
    widths.dedup();
    for width in widths {
        let columns: Vec<_> = leaving
            .iter()
            .filter(|(below, _)| *below >= width)
            .map(|(_, column)| column.clone())
            .collect();
        leave_out(&bin, width, &columns);
    }
    bin
}

/// Hide columns while the page is narrower than `width` pixels
fn leave_out(bin: &adw::BreakpointBin, width: i32, columns: &[gtk::ColumnViewColumn]) {
    let condition = adw::BreakpointCondition::new_length(
        adw::BreakpointConditionLengthType::MaxWidth,
        f64::from(width - 1),
        adw::LengthUnit::Px,
    );
    let breakpoint = adw::Breakpoint::new(condition);
    for column in columns {
        breakpoint.add_setter(column, "visible", Some(&false.to_value()));
    }
    bin.add_breakpoint(breakpoint);
}
