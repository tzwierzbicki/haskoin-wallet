pub mod edit;
pub mod failure;
pub mod ledger;
pub mod overview;
mod qr;
pub mod receive;
pub mod reports;
pub mod sync;

use adw::prelude::*;
use gtk::Orientation::{Horizontal, Vertical};

pub fn label(text: &str, class: &str) -> gtk::Label {
    gtk::Label::builder()
        .label(text)
        .xalign(0.0)
        .css_classes([class])
        .build()
}

pub fn wrapped(text: &str, class: &str) -> gtk::Label {
    let label = label(text, class);
    label.set_wrap(true);
    label.set_wrap_mode(gtk::pango::WrapMode::WordChar);
    // A hyphen inserted at a line break looks like part of an address or ID.
    let attributes = gtk::pango::AttrList::new();
    attributes.insert(gtk::pango::AttrInt::new_insert_hyphens(false));
    label.set_attributes(Some(&attributes));
    label
}

pub fn copy_button(what: &str, text: &str) -> gtk::Button {
    let title = format!("Copy {what}");
    let button = gtk::Button::builder()
        .icon_name("edit-copy-symbolic")
        .css_classes(["flat", "copy-value"])
        .tooltip_text(&title)
        .valign(gtk::Align::Center)
        .build();
    button.update_property(&[gtk::accessible::Property::Label(&title)]);
    let value = text.to_owned();
    let message = format!("{what} copied");
    button.connect_clicked(move |button| {
        button.clipboard().set_text(&value);
        if let Some(overlay) = button
            .ancestor(adw::ToastOverlay::static_type())
            .and_downcast::<adw::ToastOverlay>()
        {
            overlay.add_toast(adw::Toast::builder().title(&message).timeout(2).build());
        }
    });
    button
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
    let detail = if portfolio.name == format!("portfolio{}", portfolio.portfolio) {
        format!("wallet{}", portfolio.wallet)
    } else {
        format!(
            "wallet{}  ·  portfolio{}",
            portfolio.wallet, portfolio.portfolio
        )
    };
    identity.append(&name);
    identity.append(&flexible(&detail, "identity-detail"));
    identity
}

fn network_icon(network: &str) -> gtk::gdk::Paintable {
    let snapshot = gtk::Snapshot::new();
    let cr = snapshot.append_cairo(&gtk::graphene::Rect::new(0., 0., 24., 24.));
    // Colour and tilt identify the currency. Only mainnets use solid coins.
    let ((red, green, blue), angle) = match network {
        "btc" => ((0.95, 0.52, 0.06), 0.24),
        "btctest" | "btctest4" | "btcreg" => ((0.81, 0.46, 0.05), 0.24),
        "bch" | "bchtest3" | "bchtest4" | "bchreg" => ((0.03, 0.60, 0.37), -0.24),
        _ => ((0.38, 0.47, 0.58), 0.0),
    };
    let solid = matches!(network, "btc" | "bch");
    cr.set_source_rgb(red, green, blue);
    cr.translate(12., 12.);
    if solid {
        cr.arc(0., 0., 12., 0., std::f64::consts::TAU);
        cr.fill().ok();
        cr.set_source_rgb(1., 1., 1.);
    } else {
        cr.arc(0., 0., 11., 0., std::f64::consts::TAU);
        cr.set_line_width(2.);
        cr.stroke().ok();
    }
    cr.rotate(angle);
    for x in [-2.5, 0.5] {
        cr.rectangle(x, -8., 1.4, 16.);
    }
    cr.rectangle(-5., -6., 6., 12.);
    cr.fill().ok();
    cr.move_to(1., -6.);
    cr.curve_to(6., -6., 6., -1.5, 3.5, -0.5);
    cr.curve_to(7., 0., 6., 6., 1., 6.);
    cr.fill().ok();
    if solid {
        cr.set_source_rgb(red, green, blue);
    } else {
        cr.set_operator(gtk::cairo::Operator::Clear);
    }
    for y in [-4., 1.] {
        cr.move_to(-1.5, y);
        cr.curve_to(3.5, y - 0.4, 3.5, y + 3.4, -1.5, y + 3.);
        cr.fill().ok();
    }
    drop(cr);
    snapshot.to_paintable(None).expect("a network symbol")
}
