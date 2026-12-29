//! Encode the full address shown in the inspector without a payment amount.

use adw::prelude::*;
use qrcode::{Color, QrCode};

pub(super) fn address(text: &str) -> gtk::Widget {
    match QrCode::new(text.as_bytes()) {
        Ok(code) => qr(code).upcast(),
        Err(_) => super::wrapped("QR code unavailable", "subtle").upcast(),
    }
}

// Keep four blank modules around the code, even in dark mode. Integer
// module sizes keep edges sharp at the chosen width.
fn qr(code: QrCode) -> gtk::DrawingArea {
    let width = code.width();
    let scale = (192 / (width + 8)).max(1);
    let size = ((width + 8) * scale) as i32;
    let area = gtk::DrawingArea::builder()
        .css_classes(["address-qr"])
        .content_width(size)
        .content_height(size)
        .halign(gtk::Align::Center)
        .valign(gtk::Align::Center)
        .margin_top(6)
        .accessible_role(gtk::AccessibleRole::Img)
        .build();
    area.update_property(&[gtk::accessible::Property::Label("Address QR code")]);
    area.set_draw_func(move |_, cr, _, _| {
        cr.set_source_rgb(1., 1., 1.);
        cr.paint().ok();
        cr.scale(scale as f64, scale as f64);
        cr.set_source_rgb(0., 0., 0.);
        for y in 0..width {
            for x in 0..width {
                if code[(x, y)] == Color::Dark {
                    cr.rectangle((x + 4) as f64, (y + 4) as f64, 1., 1.);
                }
            }
        }
        cr.fill().ok();
    });
    area
}
