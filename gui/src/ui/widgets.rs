//! The parts the screens share: an amount, a tag, the logo, a QR code, the
//! balance chart, and the frame of a page.

use std::f64::consts::PI;
use std::rc::Rc;

use adw::prelude::*;
use gtk::{cairo, gdk};

use super::App;
use crate::format;
use crate::model::{Direction, Network, Status, Time, Transaction, name_bits};

/// The frame of a page: a header bar over a scrolled, clamped column
pub struct Frame {
    pub page: adw::NavigationPage,
    pub header: adw::HeaderBar,
    pub view: adw::ToolbarView,
}

pub fn page(title: &str, child: &impl IsA<gtk::Widget>) -> Frame {
    let clamp = adw::Clamp::builder()
        .maximum_size(880)
        .tightening_threshold(600)
        .child(child)
        .build();
    let scrolled = gtk::ScrolledWindow::builder()
        .hscrollbar_policy(gtk::PolicyType::Never)
        .vexpand(true)
        .child(&clamp)
        .build();
    let header = adw::HeaderBar::new();
    let view = adw::ToolbarView::new();
    view.add_top_bar(&header);
    view.set_content(Some(&scrolled));
    Frame {
        page: adw::NavigationPage::new(&view, title),
        header,
        view,
    }
}

/// The column of a page, its sections apart
pub fn column() -> gtk::Box {
    let column = gtk::Box::new(gtk::Orientation::Vertical, 24);
    column.set_margin_top(24);
    column.set_margin_bottom(32);
    column.set_margin_start(16);
    column.set_margin_end(16);
    column
}

pub fn label(text: &str, classes: &[&str]) -> gtk::Label {
    let label = gtk::Label::new(Some(text));
    label.set_xalign(0.0);
    for class in classes {
        label.add_css_class(class);
    }
    label
}

pub fn hbox(spacing: i32) -> gtk::Box {
    gtk::Box::new(gtk::Orientation::Horizontal, spacing)
}

pub fn vbox(spacing: i32) -> gtk::Box {
    gtk::Box::new(gtk::Orientation::Vertical, spacing)
}

pub fn button(label: &str, classes: &[&str]) -> gtk::Button {
    let button = gtk::Button::with_label(label);
    button.set_valign(gtk::Align::Center);
    for class in classes {
        button.add_css_class(class);
    }
    button
}

pub fn group(title: &str) -> adw::PreferencesGroup {
    adw::PreferencesGroup::builder().title(title).build()
}

/// A row that shows a field and its value, as the transaction view does
pub fn property(title: &str, value: &str) -> adw::ActionRow {
    let row = adw::ActionRow::builder()
        .title(title)
        .subtitle(value)
        .use_markup(false)
        .subtitle_selectable(true)
        .build();
    row.add_css_class("property");
    row
}

/// The sign an amount shows before it
#[derive(Clone, Copy)]
pub enum Sign {
    None,
    Of(Direction),
}

impl Sign {
    fn text(self) -> &'static str {
        match self {
            Sign::None => "",
            Sign::Of(Direction::Incoming) => "+",
            Sign::Of(Direction::Outgoing) => "−",
        }
    }
}

/// An amount in the unit of the app. A click on it shows every amount in
/// the next unit: btc, bit, sat.
pub fn amount(app: &Rc<App>, sat: u64, network: Network, sign: Sign) -> gtk::Label {
    let label = gtk::Label::new(None);
    label.add_css_class("numeric");
    label.add_css_class("amount");
    if let Sign::Of(Direction::Incoming) = sign {
        label.add_css_class("incoming");
    }
    label.set_xalign(1.0);
    label.set_tooltip_text(Some("Click to change the unit"));
    label.set_cursor_from_name(Some("pointer"));
    let show = move |label: &gtk::Label, unit| {
        label.set_markup(&format::amount_markup(sat, unit, network, sign.text()));
    };
    show(&label, app.unit());

    let click = gtk::GestureClick::new();
    // Claimed on the press, so a row under the amount does not open
    click.connect_pressed(|gesture, _, _, _| {
        gesture.set_state(gtk::EventSequenceState::Claimed);
    });
    let weak = Rc::downgrade(app);
    click.connect_released(move |_, _, _, _| {
        if let Some(app) = weak.upgrade() {
            app.set_unit(app.unit().next());
        }
    });
    label.add_controller(click);

    let weak = label.downgrade();
    app.watch_unit(move |unit| weak.upgrade().map(|label| show(&label, unit)).is_some());
    label
}

/// A tag in its colour
pub fn tag_pill(app: &App, name: &str) -> gtk::Label {
    let pill = gtk::Label::new(Some(name));
    pill.add_css_class("tag-pill");
    let colour = app.data().tag(name).map(|tag| tag.colour.css_class());
    pill.add_css_class(colour.unwrap_or("tag-plain"));
    pill.set_valign(gtk::Align::Center);
    pill
}

pub fn tag_pills(app: &App, names: &[String]) -> gtk::Box {
    let pills = hbox(4);
    pills.set_valign(gtk::Align::Center);
    for name in names {
        pills.append(&tag_pill(app, name));
    }
    pills
}

/// An icon in a coloured circle; the class names the colour
pub fn icon_badge(icon: &str, class: &str) -> gtk::Box {
    let image = gtk::Image::from_icon_name(icon);
    image.set_vexpand(true);
    let badge = vbox(0);
    badge.append(&image);
    badge.set_css_classes(&["direction", class]);
    badge.set_valign(gtk::Align::Center);
    badge
}

/// The direction of a transaction in a coloured circle: in, out, or
/// pending in the wallet
pub fn direction_badge(tx: &Transaction) -> gtk::Box {
    match tx.status {
        Status::NotSigned => return icon_badge("document-edit-symbolic", "pending"),
        Status::Signed => return icon_badge("mail-send-symbolic", "pending"),
        Status::Confirmed(_) | Status::Unconfirmed => {}
    }
    match tx.direction {
        Direction::Incoming => icon_badge("go-down-symbolic", "incoming"),
        Direction::Outgoing => icon_badge("go-up-symbolic", "outgoing"),
    }
}

/// A button that copies a text and says so
pub fn copy_button(app: &Rc<App>, text: &str, what: &str) -> gtk::Button {
    let button = gtk::Button::from_icon_name("edit-copy-symbolic");
    button.add_css_class("flat");
    button.set_valign(gtk::Align::Center);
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
/// strong square for a set bit, then the name for a reader of letters
pub fn logo(square: i32) -> gtk::Box {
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
                let alpha = if set { 1.0 } else { 0.22 };
                cr.set_source_rgba(
                    colour.red().into(),
                    colour.green().into(),
                    colour.blue().into(),
                    alpha,
                );
                let (x, y) = (col as f64 * (s + g), row as f64 * (s + g));
                rounded_rect(cr, x, y, s, s, s * 0.22);
                cr.fill().ok();
            }
        }
    });
    let name = gtk::Label::new(Some("hw"));
    name.add_css_class("logo-name");
    name.set_valign(gtk::Align::Center);
    let logo = hbox(square);
    logo.append(&area);
    logo.append(&name);
    logo
}

fn rounded_rect(cr: &cairo::Context, x: f64, y: f64, w: f64, h: f64, r: f64) {
    cr.new_sub_path();
    cr.arc(x + w - r, y + r, r, -PI / 2.0, 0.0);
    cr.arc(x + w - r, y + h - r, r, 0.0, PI / 2.0);
    cr.arc(x + r, y + h - r, r, PI / 2.0, PI);
    cr.arc(x + r, y + r, r, PI, 3.0 * PI / 2.0);
    cr.close_path();
}

/// The QR code of a text, dark on white in either style, as a phone reads
/// it best
pub fn qr_code(text: &str, size: i32) -> gtk::DrawingArea {
    let area = gtk::DrawingArea::new();
    area.set_content_width(size);
    area.set_content_height(size);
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
        rounded_rect(cr, 0.0, 0.0, side, side, 12.0);
        cr.set_source_rgb(1.0, 1.0, 1.0);
        cr.fill().ok();
        // A quiet zone of two modules around the code
        let module = side / (width + 4) as f64;
        cr.set_source_rgb(0.1, 0.12, 0.14);
        for (i, _) in dark.iter().enumerate().filter(|(_, d)| **d) {
            let (x, y) = ((i % width + 2) as f64, (i / width + 2) as f64);
            // A hair wider than the module, so no seam shows between two
            cr.rectangle(x * module, y * module, module + 0.3, module + 0.3);
        }
        cr.fill().ok();
    });
    area
}

/// The balance after each transaction as a step line over a soft fill,
/// from the creation of the portfolio to now. A tooltip gives the balance
/// under the pointer.
pub fn balance_chart(
    app: &Rc<App>,
    network: Network,
    points: Vec<(Time, u64)>,
    now: Time,
) -> gtk::DrawingArea {
    let area = gtk::DrawingArea::new();
    area.set_content_height(170);
    area.set_hexpand(true);
    area.add_css_class("chart");
    let chart = Rc::new(Chart { points, now });
    let drawn = chart.clone();
    area.set_draw_func(move |area, cr, w, h| {
        drawn.draw(cr, area.color(), f64::from(w), f64::from(h))
    });
    area.set_has_tooltip(true);
    let weak = Rc::downgrade(app);
    area.connect_query_tooltip(move |area, x, _, _, tooltip| {
        let text = weak.upgrade().and_then(|app| {
            let (time, balance) = chart.at(f64::from(x), f64::from(area.width()))?;
            Some(format!(
                "{}\n{}",
                format::date(time),
                format::amount(balance, app.unit(), network)
            ))
        });
        tooltip.set_text(text.as_deref());
        text.is_some()
    });
    area
}

struct Chart {
    points: Vec<(Time, u64)>,
    now: Time,
}

const AXIS: f64 = 18.0;
const TOP: f64 = 10.0;

impl Chart {
    fn start(&self) -> Time {
        self.points.first().map_or(self.now, |p| p.0)
    }

    fn x(&self, time: Time, w: f64) -> f64 {
        let span = (self.now.0 - self.start().0).max(1) as f64;
        (time.0 - self.start().0) as f64 / span * (w - 8.0) + 4.0
    }

    fn y(&self, balance: u64, h: f64) -> f64 {
        let top = self.points.iter().map(|p| p.1).max().unwrap_or(0).max(1) as f64 * 1.12;
        TOP + (1.0 - balance as f64 / top) * (h - AXIS - TOP)
    }

    /// The balance at a point of the width, after the last transaction
    /// before it
    fn at(&self, x: f64, w: f64) -> Option<(Time, u64)> {
        self.points
            .iter()
            .rev()
            .find(|p| self.x(p.0, w) <= x)
            .copied()
    }

    fn draw(&self, cr: &cairo::Context, colour: gdk::RGBA, w: f64, h: f64) {
        let (r, g, b) = (
            colour.red().into(),
            colour.green().into(),
            colour.blue().into(),
        );
        let Some(&(_, first)) = self.points.first() else {
            return;
        };
        let bottom = h - AXIS;
        let trace = |cr: &cairo::Context| {
            cr.move_to(self.x(self.start(), w), self.y(first, h));
            let mut last = first;
            for &(time, balance) in &self.points[1..] {
                cr.line_to(self.x(time, w), self.y(last, h));
                cr.line_to(self.x(time, w), self.y(balance, h));
                last = balance;
            }
            cr.line_to(self.x(self.now, w), self.y(last, h));
            last
        };
        // The fill, fading down to the axis
        let last = trace(cr);
        cr.line_to(self.x(self.now, w), bottom);
        cr.line_to(self.x(self.start(), w), bottom);
        cr.close_path();
        let fade = cairo::LinearGradient::new(0.0, TOP, 0.0, bottom);
        fade.add_color_stop_rgba(0.0, r, g, b, 0.32);
        fade.add_color_stop_rgba(1.0, r, g, b, 0.02);
        cr.set_source(&fade).ok();
        cr.fill().ok();
        // The line
        trace(cr);
        cr.set_source_rgb(r, g, b);
        cr.set_line_width(2.2);
        cr.set_line_join(cairo::LineJoin::Round);
        cr.stroke().ok();
        // Now: a dot with a halo
        let (x, y) = (self.x(self.now, w) - 1.0, self.y(last, h));
        cr.set_source_rgba(r, g, b, 0.25);
        cr.arc(x - 4.0, y, 8.0, 0.0, 2.0 * PI);
        cr.fill().ok();
        cr.set_source_rgb(r, g, b);
        cr.arc(x - 4.0, y, 4.0, 0.0, 2.0 * PI);
        cr.fill().ok();
        self.draw_months(cr, w, h);
    }

    /// The first day of each month, on the axis
    fn draw_months(&self, cr: &cairo::Context, w: f64, h: f64) {
        let (mut year, mut month, _) = self.start().date();
        cr.select_font_face("Sans", cairo::FontSlant::Normal, cairo::FontWeight::Normal);
        cr.set_font_size(11.0);
        loop {
            (year, month) = if month == 12 {
                (year + 1, 1)
            } else {
                (year, month + 1)
            };
            let first = Time::at(year, month, 1, 0, 0);
            if first > self.now {
                break;
            }
            let x = self.x(first, w);
            cr.set_source_rgba(0.5, 0.5, 0.5, 0.25);
            cr.rectangle(x, TOP, 1.0, h - AXIS - TOP);
            cr.fill().ok();
            cr.set_source_rgba(0.5, 0.5, 0.5, 0.9);
            cr.move_to(x + 4.0, h - 4.0);
            cr.show_text(format::month(first)).ok();
        }
    }
}
