//! The bar chart of the summary: for each month, what came in, in the
//! accent colour, beside what went out, in grey, over two or three faint
//! lines of a scale. Each bar is a box of the window, so the months and
//! the scale read in the font of the system.

use adw::prelude::*;

use super::widgets::{hbox, label, mark, vbox};
use crate::figures::{self, MonthFigures};
use crate::format;
use crate::model::{Network, Unit};

/// The height of the plot, from the baseline to the last line of the scale
const HEIGHT: f64 = 146.0;
/// Half the height of a value of the scale: the room above the plot, so
/// that the value of its top line is not cut
const HALF_VALUE: i32 = 8;

/// A bar chart of the months, oldest at the left: incoming in the accent
/// colour, outgoing in grey, to the scale of the lines behind them
pub fn monthly(months: &[MonthFigures], unit: Unit, network: Network) -> gtk::Box {
    let top = months
        .iter()
        .map(|m| m.flows.incoming.max(m.flows.outgoing))
        .max()
        .unwrap_or(0);
    let lines = figures::chart_lines(top);
    let scale = lines.last().copied().unwrap_or(1);
    let columns = hbox(0);
    columns.set_homogeneous(true);
    columns.set_hexpand(true);
    columns.add_css_class("chart-months");
    for month in months {
        columns.append(&column(month, scale, unit, network));
    }
    // The values of the scale and the room at the left of the months
    // take the width of the widest value
    let values = gtk::SizeGroup::new(gtk::SizeGroupMode::Horizontal);
    let room = hbox(0);
    values.add_widget(&room);
    let plot = hbox(8);
    plot.set_margin_top(HALF_VALUE);
    plot.append(&room);
    plot.append(&columns);
    // The lines of the scale and the plot share one cell of a grid, which
    // draws its children in order: the bars over the lines
    let layers = gtk::Grid::new();
    for value in lines {
        layers.attach(&scale_line(value, scale, unit, &values), 0, 0, 1, 1);
    }
    layers.attach(&plot, 0, 0, 1, 1);
    let chart = vbox(8);
    chart.add_css_class("chart");
    chart.append(&layers);
    chart
}

/// A line of the scale across the plot, with its value at its left
fn scale_line(value: u64, scale: u64, unit: Unit, values: &gtk::SizeGroup) -> gtk::Box {
    let text = label(
        &format::amount_parts(value, unit).0,
        &["caption", "dim-label", "numeric"],
    );
    text.set_xalign(1.0);
    values.add_widget(&text);
    let line = hbox(0);
    line.add_css_class("chart-line");
    line.set_hexpand(true);
    line.set_valign(gtk::Align::Center);
    let row = hbox(8);
    row.append(&text);
    row.append(&line);
    row.set_valign(gtk::Align::Start);
    // The middle of the value on the line: HALF_VALUE above the plot,
    // then the height of the line from the top of the plot
    row.set_margin_top(HEIGHT as i32 - bar_height(value, scale));
    row
}

/// The height of a bar of a value, to the scale of the last line
fn bar_height(value: u64, scale: u64) -> i32 {
    (value as f64 / scale as f64 * HEIGHT).round() as i32
}

/// Key for the two series, beside the network selector.
pub fn legend() -> gtk::Box {
    let legend = hbox(16);
    legend.set_halign(gtk::Align::End);
    for (class, name) in [("bar-in", "Incoming"), ("bar-out", "Outgoing")] {
        let key = hbox(6);
        key.append(&mark(class));
        key.append(&label(name, &["caption", "dim-label"]));
        legend.append(&key);
    }
    legend
}

/// Center the two bars over the month label with room on both sides.
fn column(month: &MonthFigures, scale: u64, unit: Unit, network: Network) -> gtk::Box {
    let bars = hbox(4);
    bars.set_homogeneous(true);
    bars.set_valign(gtk::Align::End);
    bars.append(&hbox(0));
    bars.append(&hbox(0));
    for (class, value) in [
        ("bar-in", month.flows.incoming),
        ("bar-out", month.flows.outgoing),
    ] {
        let bar = hbox(0);
        bar.add_css_class("bar");
        bar.add_css_class(class);
        let height = bar_height(value, scale);
        bar.set_size_request(-1, height.max(if value > 0 { 2 } else { 0 }));
        bar.set_valign(gtk::Align::End);
        bars.append(&bar);
    }
    bars.append(&hbox(0));
    bars.append(&hbox(0));
    let area = vbox(0);
    area.set_size_request(-1, HEIGHT as i32);
    area.add_css_class("chart-area");
    area.append(&bars);
    bars.set_vexpand(true);
    let name = label(format::month_short(month.month), &["caption", "dim-label"]);
    name.set_xalign(0.5);
    let column = vbox(6);
    column.append(&area);
    column.append(&name);
    column.set_tooltip_text(Some(&format!(
        "{}\nIncoming {}\nOutgoing {}",
        format::month_name(month.month),
        format::amount(month.flows.incoming, unit, network),
        format::amount(month.flows.outgoing, unit, network),
    )));
    column
}

/// Balance at each transaction since the portfolio opened. Horizontal
/// spacing represents elapsed time. Each network uses its own zero-based scale.
pub fn history(app: &super::App, network: Network) -> gtk::DrawingArea {
    let portfolio = app.portfolio();
    let start = portfolio.created.0;
    let end = app.data().now.0;
    let span = (end - start).max(1) as f64;
    let mut history: Vec<_> = portfolio
        .transactions
        .iter()
        .filter(|tx| tx.network == network && tx.counts())
        .collect();
    history.sort_by_key(|tx| tx.time);
    let mut balance = 0;
    let points: Vec<_> = history
        .into_iter()
        .map(|tx| {
            balance += tx.signed_amount();
            let time = ((tx.time.0 - start) as f64 / span).clamp(0., 1.);
            (time, balance.max(0) as u64)
        })
        .collect();
    let peak = points.iter().map(|p| p.1).max().unwrap_or(0).max(1) as f64;
    let area = gtk::DrawingArea::builder()
        .content_width(142)
        .content_height(40)
        .tooltip_text("Balance since the portfolio opened")
        .css_classes(["accent"])
        .build();
    area.set_draw_func(move |area, cr, w, h| {
        let color = area.color();
        let (r, g, b) = (
            color.red() as f64,
            color.green() as f64,
            color.blue() as f64,
        );
        let width = (w - 8) as f64;
        let base = (h - 4) as f64;
        let mut y = base;
        cr.move_to(1., y);
        for &(time, amount) in &points {
            let x = 1. + time * width;
            cr.line_to(x, y);
            y = base - (base - 4.) * amount as f64 / peak;
            cr.line_to(x, y);
        }
        cr.line_to(width + 1., y);
        cr.set_source_rgb(r, g, b);
        cr.set_line_width(1.8);
        cr.set_line_join(gtk::cairo::LineJoin::Round);
        cr.stroke_preserve().ok();
        cr.line_to(width + 1., base);
        cr.close_path();
        let fill = gtk::cairo::LinearGradient::new(0., 0., 0., base);
        fill.add_color_stop_rgba(0., r, g, b, 0.22);
        fill.add_color_stop_rgba(1., r, g, b, 0.02);
        cr.set_source(&fill).ok();
        cr.fill().ok();
        cr.arc(width + 1., y, 3., 0., std::f64::consts::TAU);
        cr.set_source_rgb(r, g, b);
        cr.fill().ok();
    });
    area
}
