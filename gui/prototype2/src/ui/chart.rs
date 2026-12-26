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
const HEIGHT: f64 = 112.0;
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

/// A month: its two bars on the baseline, and its name below. The bars
/// take half the width of the month, a quarter each, between two
/// quarters of room.
fn column(month: &MonthFigures, scale: u64, unit: Unit, network: Network) -> gtk::Box {
    let bars = hbox(3);
    bars.set_homogeneous(true);
    bars.set_valign(gtk::Align::End);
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
