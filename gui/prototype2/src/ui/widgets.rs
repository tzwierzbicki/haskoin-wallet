//! The parts the screens share: labels and boxes, a strip of figures, the
//! fields of the inspector, a tag, a status, the logo and a QR code.

use std::rc::Rc;

use adw::prelude::*;

use super::App;
use super::table::escape;
use crate::format;
use crate::model::{Network, Status, Unit, name_bits};

/// A label aligned at the left, with classes
pub fn label(text: &str, classes: &[&str]) -> gtk::Label {
    let label = gtk::Label::new(Some(text));
    label.set_xalign(0.0);
    for class in classes {
        label.add_css_class(class);
    }
    label
}

/// A label of Pango markup, made by the caller from escaped parts
pub fn markup(markup: &str, classes: &[&str]) -> gtk::Label {
    let label = label("", classes);
    label.set_markup(markup);
    label
}

/// A horizontal box
pub fn hbox(spacing: i32) -> gtk::Box {
    gtk::Box::new(gtk::Orientation::Horizontal, spacing)
}

/// A vertical box
pub fn vbox(spacing: i32) -> gtk::Box {
    gtk::Box::new(gtk::Orientation::Vertical, spacing)
}

/// A button of text, with classes
pub fn button(label: &str, classes: &[&str]) -> gtk::Button {
    let button = gtk::Button::with_label(label);
    button.set_valign(gtk::Align::Center);
    for class in classes {
        button.add_css_class(class);
    }
    button
}

/// A drop-down of names, after a first choice that names none of them
pub fn choice(none: &str, names: &[String]) -> gtk::DropDown {
    let mut options = vec![none];
    options.extend(names.iter().map(String::as_str));
    gtk::DropDown::from_strings(&options)
}

/// A form: each field with its name at its left, dimmed. A field that is
/// hidden hides its name too.
pub fn form(fields: &[(&str, gtk::Widget)]) -> gtk::Grid {
    let grid = gtk::Grid::builder()
        .column_spacing(24)
        .row_spacing(12)
        .build();
    grid.add_css_class("form-fields");
    for (row, (name, widget)) in fields.iter().enumerate() {
        let name = label(name, &["dim-label", "form-name"]);
        name.set_width_request(96);
        name.set_valign(gtk::Align::Start);
        widget
            .bind_property("visible", &name, "visible")
            .sync_create()
            .build();
        grid.attach(&name, 0, row as i32, 1, 1);
        grid.attach(widget, 1, row as i32, 1, 1);
    }
    grid
}

/// A space that pushes what follows it to the end of a box
pub fn spacer() -> gtk::Box {
    let spacer = hbox(0);
    spacer.set_hexpand(true);
    spacer
}

/// A page that scrolls, its sections one under the other, apart
pub fn scrolled_page(sections: &[gtk::Widget]) -> gtk::ScrolledWindow {
    let column = vbox(0);
    column.add_css_class("page");
    for section in sections {
        column.append(section);
    }
    gtk::ScrolledWindow::builder()
        .hscrollbar_policy(gtk::PolicyType::Never)
        .vexpand(true)
        .child(&column)
        .build()
}

/// A section of a page: a title, a widget at the end of its line, and
/// its content, with a hairline above it
pub fn section(
    title: &str,
    end: Option<&gtk::Widget>,
    content: &impl IsA<gtk::Widget>,
) -> gtk::Widget {
    let heading = hbox(12);
    heading.add_css_class("section-heading");
    heading.append(&label(title, &["heading"]));
    heading.append(&spacer());
    if let Some(end) = end {
        heading.append(end);
    }
    let section = vbox(0);
    section.add_css_class("section");
    section.append(&heading);
    section.append(content);
    section.upcast()
}

/// A figure of a strip: its caption, then its value, large
pub struct Figure {
    pub caption: &'static str,
    pub markup: String,
    pub unit: Option<&'static str>,
}

impl Figure {
    /// An amount, its unit after it
    pub fn amount(caption: &'static str, sat: u64, unit: Unit, network: Network) -> Figure {
        Figure {
            caption,
            markup: format::figure_markup(sat, unit),
            unit: Some(format::unit_name(unit, network)),
        }
    }

    /// A count, with no unit
    pub fn count(caption: &'static str, count: usize) -> Figure {
        Figure {
            caption,
            markup: count.to_string(),
            unit: None,
        }
    }
}

/// A strip of figures side by side, each with its caption above it
pub fn strip(figures: Vec<Figure>) -> gtk::Box {
    let strip = hbox(0);
    strip.add_css_class("strip");
    for figure in figures {
        strip.append(&figure_cell(&figure));
    }
    strip
}

fn figure_cell(figure: &Figure) -> gtk::Box {
    let value = hbox(6);
    value.append(&markup(&figure.markup, &["figure", "numeric"]));
    if let Some(unit) = figure.unit {
        let unit = label(unit, &["dim-label", "figure-unit"]);
        unit.set_valign(gtk::Align::Baseline);
        value.append(&unit);
    }
    let cell = vbox(5);
    cell.set_hexpand(figure.unit.is_some());
    cell.add_css_class("strip-figure");
    cell.append(&label(figure.caption, &["caption", "dim-label"]));
    cell.append(&value);
    cell
}

/// An amount with its unit, the unit dimmed
pub fn amount(sat: u64, unit: Unit, network: Network) -> gtk::Label {
    let name = escape(format::unit_name(unit, network));
    let text = format!(
        "{} <span alpha=\"75%\">{name}</span>",
        format::figure_markup(sat, unit)
    );
    markup(&text, &["numeric"])
}

/// The fields of the inspector: a name, dimmed, above its value
pub struct Fields {
    pub widget: gtk::Box,
}

impl Fields {
    /// No field yet
    pub fn new() -> Fields {
        let widget = vbox(0);
        widget.add_css_class("fields");
        Fields { widget }
    }

    /// A field of any widget, its name above it
    pub fn widget(&self, name: &str, value: &impl IsA<gtk::Widget>) {
        let field = vbox(2);
        field.add_css_class("field");
        field.append(&label(name, &["caption", "dim-label"]));
        field.append(value);
        self.widget.append(&field);
    }

    /// A field of text
    pub fn text(&self, name: &str, value: &str) -> gtk::Label {
        let value = label(value, &[]);
        value.set_wrap(true);
        value.set_selectable(true);
        self.widget(name, &value);
        value
    }

    /// A txid, an address or a path, broken anywhere it must be
    pub fn mono(&self, name: &str, value: &str) -> gtk::Label {
        let value = mono_label(value);
        self.widget(name, &value);
        value
    }

    /// A value with a button after it, as a txid and its copy button
    pub fn with_button(&self, name: &str, value: &gtk::Label, button: &gtk::Button) {
        let line = hbox(8);
        value.set_hexpand(true);
        line.append(value);
        button.set_valign(gtk::Align::Start);
        line.append(button);
        self.widget(name, &line);
    }
}

/// An address or a txid: monospace, wrapped, selectable
pub fn mono_label(text: &str) -> gtk::Label {
    let value = label(text, &["monospace"]);
    value.set_wrap(true);
    // Groups of characters break between groups; a txid, one word,
    // anywhere
    value.set_wrap_mode(gtk::pango::WrapMode::WordChar);
    // A txid cut at the end of a line takes no hyphen: it would read as
    // one of its characters
    let attributes = gtk::pango::AttrList::new();
    attributes.insert(gtk::pango::AttrInt::new_insert_hyphens(false));
    value.set_attributes(Some(&attributes));
    value.set_selectable(true);
    value
}

/// Two fields on one line, as the fee and its rate
pub fn pair(fields: &Fields, first: (&str, &str), second: (&str, &str)) {
    let line = hbox(12);
    line.set_homogeneous(true);
    for (name, value) in [first, second] {
        let field = vbox(2);
        field.append(&label(name, &["caption", "dim-label"]));
        let value = label(value, &["numeric"]);
        value.set_wrap(true);
        value.set_selectable(true);
        field.append(&value);
        line.append(&field);
    }
    fields.widget.append(&line);
    line.add_css_class("field");
}

/// The head of the inspector: what the item is, large, then a line about it
pub fn inspector_head(title: &str, line: &impl IsA<gtk::Widget>) -> gtk::Box {
    let head = vbox(6);
    head.add_css_class("inspector-head");
    let title = label(title, &["inspector-title"]);
    title.set_wrap(true);
    title.set_wrap_mode(gtk::pango::WrapMode::WordChar);
    head.append(&title);
    head.append(line);
    head
}

/// A part of the inspector under a small title, with a hairline above
pub fn inspector_part(title: &str, content: &impl IsA<gtk::Widget>) -> gtk::Box {
    let part = vbox(8);
    part.add_css_class("inspector-part");
    part.append(&label(title, &["caption-heading", "dim-label"]));
    part.append(content);
    part
}

/// A tag: its square of colour and its name
pub fn tag_chip(app: &App, name: &str) -> gtk::Box {
    let class = app.data().tag(name).map(|t| t.colour.css_class());
    let chip = hbox(6);
    chip.append(&mark(class.unwrap_or("tag-plain")));
    chip.append(&label(name, &[]));
    chip
}

/// The tags of something, each with its square, or "none"
pub fn tag_chips(app: &App, names: &[String]) -> adw::WrapBox {
    let chips = adw::WrapBox::builder()
        .valign(gtk::Align::Center)
        .child_spacing(14)
        .line_spacing(6)
        .build();
    for name in names {
        chips.append(&tag_chip(app, name));
    }
    if names.is_empty() {
        chips.append(&label("none", &["dim-label"]));
    }
    chips
}

/// A small square or dot; its class gives its shape and colour
pub fn mark(class: &str) -> gtk::Box {
    let mark = hbox(0);
    mark.set_css_classes(&["mark", class]);
    mark.set_valign(gtk::Align::Center);
    mark
}

/// The mark of a status: amber for what waits for the user, hollow for
/// what waits for a block, none for a transaction in a block
pub fn status_mark(status: Status) -> Option<&'static str> {
    match status {
        Status::NotSigned | Status::Signed => Some("status-waiting"),
        Status::Unconfirmed => Some("status-unconfirmed"),
        Status::Confirmed(_) => None,
    }
}

/// A status in words, with its mark
pub fn status_line(status: Status) -> gtk::Box {
    let line = hbox(8);
    if matches!(status, Status::Confirmed(_)) {
        let confirmed = gtk::Image::from_icon_name("object-select-symbolic");
        confirmed.add_css_class("accent");
        line.append(&confirmed);
    } else if let Some(class) = status_mark(status) {
        line.append(&mark(class));
    }
    let classes: &[&str] = if status.is_pending() {
        &["waiting"]
    } else {
        &[]
    };
    line.append(&label(&format::status(status), classes));
    line
}

/// A button that copies a text and says so
pub fn copy_button(app: &Rc<App>, text: &str, what: &str) -> gtk::Button {
    let button = gtk::Button::from_icon_name("edit-copy-symbolic");
    button.add_css_class("flat");
    button.set_tooltip_text(Some(&format!("Copy the {what}")));
    let (text, what) = (text.to_string(), what.to_string());
    let weak = Rc::downgrade(app);
    button.connect_clicked(move |button| {
        button.clipboard().set_text(&text);
        if let Some(app) = weak.upgrade() {
            app.toast(&format!("The {what} is copied"));
        }
    });
    button
}

/// The logo of hw: the bits of h and w as two rows of eight squares, a
/// strong square for a set bit
pub fn logo(square: i32) -> gtk::DrawingArea {
    let gap = (square / 4).max(1);
    let bits = name_bits("hw");
    let area = gtk::DrawingArea::new();
    area.set_content_width(8 * square + 7 * gap);
    area.set_content_height(2 * square + gap);
    area.add_css_class("logo");
    area.set_valign(gtk::Align::Center);
    area.set_draw_func(move |area, cr, _, _| {
        let colour = area.color();
        let (s, g) = (f64::from(square), f64::from(gap));
        for (row, byte) in bits.iter().enumerate() {
            for (col, &set) in byte.iter().enumerate() {
                let alpha = if set { 1.0 } else { 0.2 };
                cr.set_source_rgba(
                    colour.red().into(),
                    colour.green().into(),
                    colour.blue().into(),
                    alpha,
                );
                cr.rectangle(col as f64 * (s + g), row as f64 * (s + g), s, s);
                cr.fill().ok();
            }
        }
    });
    area
}

/// The QR code of a text, dark on white in either style, as a phone reads
/// it best
pub fn qr_code(text: &str, size: i32) -> gtk::DrawingArea {
    let area = gtk::DrawingArea::new();
    area.set_content_width(size);
    area.set_content_height(size);
    area.set_halign(gtk::Align::Start);
    area.add_css_class("qr-code");
    let Ok(code) = qrcode::QrCode::new(text.as_bytes()) else {
        return area;
    };
    let width = code.width();
    let dark: Vec<bool> = code
        .to_colors()
        .into_iter()
        .map(|c| c == qrcode::Color::Dark)
        .collect();
    area.set_draw_func(move |_, cr, w, h| {
        let side = f64::from(w.min(h));
        cr.set_source_rgb(1.0, 1.0, 1.0);
        cr.rectangle(0.0, 0.0, side, side);
        cr.fill().ok();
        // A quiet zone of two modules around the code
        let module = side / (width + 4) as f64;
        cr.set_source_rgb(0.08, 0.09, 0.1);
        for (i, _) in dark.iter().enumerate().filter(|(_, d)| **d) {
            let (x, y) = ((i % width + 2) as f64, (i / width + 2) as f64);
            // A hair wider than the module, so no seam shows between two
            cr.rectangle(x * module, y * module, module + 0.3, module + 0.3);
        }
        cr.fill().ok();
    });
    area
}

/// A text the user can only read, below a page that has nothing to show
pub fn empty_state(title: &str, description: &str) -> gtk::Widget {
    adw::StatusPage::builder()
        .title(title)
        .description(description)
        .vexpand(true)
        .build()
        .upcast()
}

/// One drawing for the small network symbols in the navigation and
/// summary. Draw the strokes so they are independent of font coverage.
pub fn network_icon(network: Network) -> gtk::gdk::Paintable {
    let snapshot = gtk::Snapshot::new();
    let cr = snapshot.append_cairo(&gtk::graphene::Rect::new(0., 0., 24., 24.));
    let angle = match network {
        Network::Btc => {
            cr.set_source_rgb(0.96, 0.57, 0.10);
            0.24
        }
        Network::Bch => {
            cr.set_source_rgb(0.04, 0.71, 0.55);
            -0.24
        }
    };
    let fill = cr.source();
    cr.translate(12., 12.);
    cr.arc(0., 0., 12., 0., std::f64::consts::TAU);
    cr.fill().ok();
    cr.rotate(angle);
    cr.set_source_rgb(1., 1., 1.);
    for x in [-2.5, 0.5] {
        cr.rectangle(x, -8., 1.4, 16.);
    }
    cr.rectangle(-5., -6., 6., 12.);
    cr.fill().ok();
    cr.move_to(1., -6.);
    cr.curve_to(6., -6., 6., -1.5, 3.5, -0.5);
    cr.curve_to(7., 0., 6., 6., 1., 6.);
    cr.fill().ok();
    cr.set_source(&fill).ok();
    for y in [-4., 1.] {
        cr.move_to(-1.5, y);
        cr.curve_to(3.5, y - 0.4, 3.5, y + 3.4, -1.5, y + 3.);
        cr.fill().ok();
    }
    drop(cr);
    snapshot.to_paintable(None).expect("a network symbol")
}
