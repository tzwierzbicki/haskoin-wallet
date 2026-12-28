//! Draw the amounts and balance points supplied for one network.

use adw::prelude::*;
use gtk::Orientation::{Horizontal, Vertical};

use super::month_name;
use crate::{
    format::{Unit, amount, total, unit_name},
    screens::label,
};
use hw_client::{Month, Summary};

const PLOT_HEIGHT: i32 = 146;
// Reserve space for the top tick label, which is centered on its line.
const HALF_TICK_LABEL: i32 = 8;

pub(super) fn bars(months: &[Month], network: &str, unit: Unit) -> gtk::Box {
    let peak = months
        .iter()
        .filter_map(|month| month.figures.as_ref())
        .map(|figures| figures.incoming.max(figures.outgoing))
        .max();
    // With no covered month even a zero tick would suggest a known scale.
    let ticks = peak.map(ticks).unwrap_or_default();
    let scale = ticks.last().copied().unwrap_or(1).max(1);
    let currency = unit_name(network, unit);
    let columns = gtk::Box::new(Horizontal, 0);
    columns.set_homogeneous(true);
    columns.set_hexpand(true);
    columns.add_css_class("monthly-months");
    for month in months {
        columns.append(&column(month, scale, unit, currency));
    }

    // All the tick labels and the plot's left margin share one width.
    let tick_labels = gtk::SizeGroup::new(gtk::SizeGroupMode::Horizontal);
    let margin = gtk::Box::new(Horizontal, 0);
    tick_labels.add_widget(&margin);
    let plot = gtk::Box::new(Horizontal, 8);
    plot.set_margin_top(HALF_TICK_LABEL);
    plot.append(&margin);
    plot.append(&columns);

    // Put the columns in front of the tick lines and keep their tooltips.
    let layers = gtk::Overlay::new();
    layers.set_child(Some(&gtk::Box::new(Vertical, 0)));
    for value in ticks {
        let row = tick(value, scale, unit, &tick_labels);
        layers.add_overlay(&row);
        layers.set_measure_overlay(&row, true);
    }
    layers.add_overlay(&plot);
    layers.set_measure_overlay(&plot, true);

    let chart = gtk::Box::new(Vertical, 0);
    chart.add_css_class("monthly-plot");
    chart.append(&layers);
    chart
}

/// Choose up to three evenly spaced intervals using 1, 2 or 5 times a power
/// of ten. The top tick can round past the largest amount representable in u64.
fn ticks(peak: u64) -> Vec<u128> {
    let peak = u128::from(peak);
    let mut power = 1;
    loop {
        for step in [power, 2 * power, 5 * power] {
            let count = peak.div_ceil(step);
            if count <= 3 {
                return (0..=count).map(|index| index * step).collect();
            }
        }
        power *= 10;
    }
}

fn tick(value: u128, scale: u128, unit: Unit, labels: &gtk::SizeGroup) -> gtk::Box {
    let formatted = total(value, unit);
    let text = if unit == Unit::Sat {
        &formatted
    } else {
        formatted.trim_end_matches('0').trim_end_matches('.')
    };
    let number = label(text, "caption");
    number.add_css_class("monthly-scale");
    number.set_xalign(1.0);
    labels.add_widget(&number);

    let row = gtk::Box::new(Horizontal, 8);
    row.set_can_target(false);
    row.set_valign(gtk::Align::Start);
    row.set_margin_top(PLOT_HEIGHT - height(value, scale));
    row.append(&number);
    if value > 0 {
        let line = gtk::Box::new(Horizontal, 0);
        line.add_css_class("monthly-gridline");
        line.set_hexpand(true);
        line.set_valign(gtk::Align::Center);
        row.append(&line);
    }
    row
}

fn height(value: u128, scale: u128) -> i32 {
    ((value * PLOT_HEIGHT as u128 + scale / 2) / scale) as i32
}

fn column(month: &Month, scale: u128, unit: Unit, currency: &str) -> gtk::Box {
    let name = month_name(month);
    let year = month.year;
    let area = gtk::Box::new(Vertical, 0);
    area.set_size_request(-1, PLOT_HEIGHT);
    area.add_css_class("monthly-baseline");
    let tooltip = if let Some(figures) = &month.figures {
        let pair = gtk::Box::new(Horizontal, 4);
        pair.set_homogeneous(true);
        pair.set_valign(gtk::Align::End);
        pair.set_vexpand(true);
        for _ in 0..2 {
            pair.append(&gtk::Box::new(Horizontal, 0));
        }
        pair.append(&bar(figures.incoming, scale, "bar-in"));
        pair.append(&bar(figures.outgoing, scale, "bar-out"));
        for _ in 0..2 {
            pair.append(&gtk::Box::new(Horizontal, 0));
        }
        area.append(&pair);
        format!(
            "{name} {year}\nIncoming {} {currency}\nOutgoing {} {currency}",
            amount(figures.incoming, unit),
            amount(figures.outgoing, unit),
        )
    } else {
        let missing = label("—", "caption");
        missing.add_css_class("monthly-missing");
        missing.set_xalign(0.5);
        missing.set_valign(gtk::Align::End);
        missing.set_vexpand(true);
        missing.set_margin_bottom(4);
        area.append(&missing);
        format!("{name} {year}\nHistory unavailable")
    };

    let caption = label(name, "caption");
    if month.partial {
        caption.set_text(&format!("{name}*"));
        caption.set_tooltip_text(Some("Partial month"));
    }
    caption.add_css_class("monthly-month");
    caption.set_xalign(0.5);
    let column = gtk::Box::new(Vertical, 6);
    column.set_tooltip_text(Some(&tooltip));
    column.append(&area);
    column.append(&caption);
    column
}

fn bar(value: u64, scale: u128, series: &str) -> gtk::Box {
    let bar = gtk::Box::new(Horizontal, 0);
    // Give nonzero amounts a visible mark. A zero slot still reserves width.
    if value > 0 {
        bar.add_css_class("monthly-bar");
        bar.add_css_class(series);
        bar.set_size_request(-1, height(u128::from(value), scale).max(2));
    }
    bar.set_valign(gtk::Align::End);
    bar
}

/// Hold each end-of-day balance until the next change or the last sync.
/// Calendar days are equally spaced, including across daylight saving changes.
pub(in crate::screens::overview) fn history(summary: &Summary) -> gtk::DrawingArea {
    let points = &summary.balances;
    let area = gtk::DrawingArea::builder()
        .content_width(142)
        .content_height(40)
        .css_classes(["monthly-sparkline"])
        .build();
    let Some(first) = points.first() else {
        return area;
    };
    area.set_tooltip_text(Some(&format!(
        "Confirmed balance · {} to {}",
        first.day, summary.through
    )));
    let start = first.day.ordinal();
    let span = (summary.through.ordinal() - start).max(1) as f64;
    let peak = points.iter().map(|point| point.balance).max().unwrap_or(0);
    let peak = peak.max(1) as f64;
    let points: Vec<_> = points
        .iter()
        .map(|point| {
            let time = (point.day.ordinal() - start) as f64 / span;
            (time, point.balance as f64 / peak)
        })
        .collect();
    area.set_draw_func(move |area, cr, width, height| {
        let color = area.color();
        let (r, g, b) = (
            color.red().into(),
            color.green().into(),
            color.blue().into(),
        );
        let left = 4.0;
        let right = (f64::from(width) - 4.0).max(left);
        let base = (f64::from(height) - 4.0).max(4.0);
        let y_at = |balance| base - (base - 4.0) * balance;
        let mut y = y_at(points[0].1);
        cr.move_to(left, y);
        for &(time, balance) in &points[1..] {
            let x = left + time * (right - left);
            cr.line_to(x, y);
            y = y_at(balance);
            cr.line_to(x, y);
        }
        cr.line_to(right, y);
        cr.set_source_rgb(r, g, b);
        cr.set_line_width(1.8);
        cr.set_line_join(gtk::cairo::LineJoin::Round);
        cr.stroke_preserve().ok();

        cr.line_to(right, base);
        cr.line_to(left, base);
        cr.close_path();
        let fill = gtk::cairo::LinearGradient::new(0.0, 0.0, 0.0, base);
        fill.add_color_stop_rgba(0.0, r, g, b, 0.22);
        fill.add_color_stop_rgba(1.0, r, g, b, 0.02);
        cr.set_source(&fill).ok();
        cr.fill().ok();

        cr.arc(right, y, 3.0, 0.0, std::f64::consts::TAU);
        cr.set_source_rgb(r, g, b);
        cr.fill().ok();
    });
    area
}
