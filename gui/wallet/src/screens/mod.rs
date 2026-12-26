pub mod ledger;
pub mod overview;

use adw::prelude::*;
use gtk::Orientation::{Horizontal, Vertical};

pub fn label(text: &str, class: &str) -> gtk::Label {
    gtk::Label::builder()
        .label(text)
        .xalign(0.0)
        .css_classes([class])
        .build()
}

pub fn flexible(text: &str, class: &str) -> gtk::Label {
    let label = label(text, class);
    label.set_hexpand(true);
    label.set_ellipsize(gtk::pango::EllipsizeMode::End);
    label.set_tooltip_text(Some(text));
    label
}

pub fn status(title: &str, message: &str, icon: &str) -> gtk::Widget {
    adw::StatusPage::builder()
        .icon_name(icon)
        .title(title)
        .description(message)
        .build()
        .upcast()
}

pub fn brand() -> gtk::Box {
    let brand = gtk::Box::new(Horizontal, 11);
    let mark = gtk::DrawingArea::builder()
        .content_width(31)
        .content_height(7)
        .valign(gtk::Align::Center)
        .build();
    mark.set_draw_func(|_, cr, _, _| {
        for (row, byte) in b"hw".iter().enumerate() {
            for column in 0..8 {
                let alpha = if byte & (128 >> column) == 0 {
                    0.2
                } else {
                    1.0
                };
                cr.set_source_rgba(0.38, 0.89, 0.78, alpha);
                cr.rectangle(f64::from(column * 4), (row * 4) as f64, 3., 3.);
                cr.fill().ok();
            }
        }
    });
    brand.append(&mark);
    brand.append(&label("Haskoin Wallet", "brand-name"));
    brand
}

pub fn identity(portfolio: &hw_client::Portfolio) -> gtk::Box {
    let identity = gtk::Box::new(Vertical, 1);
    identity.add_css_class("identity");
    let name = flexible(&portfolio.name, "heading");
    name.set_max_width_chars(32);
    let detail = format!(
        "wallet{}  ·  portfolio{}",
        portfolio.wallet, portfolio.portfolio
    );
    identity.append(&name);
    identity.append(&label(&detail, "identity-detail"));
    identity
}

fn network_icon(network: &str) -> gtk::gdk::Paintable {
    let snapshot = gtk::Snapshot::new();
    let cr = snapshot.append_cairo(&gtk::graphene::Rect::new(0., 0., 24., 24.));
    let angle = match network {
        "btc" => {
            cr.set_source_rgb(0.96, 0.57, 0.10);
            0.24
        }
        "bch" => {
            cr.set_source_rgb(0.04, 0.71, 0.55);
            -0.24
        }
        _ => {
            cr.set_source_rgb(0.38, 0.47, 0.58);
            0.0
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
