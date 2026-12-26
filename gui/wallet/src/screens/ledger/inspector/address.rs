//! Show the exact address supplied by hw in text, clipboard and QR form.

use super::super::addresses;
use super::{Amounts, field, identifier, label, section, tags, wrapped};
use adw::prelude::*;
use gtk::Orientation::Vertical;
use hw_client::Address;
use qrcode::{Color, QrCode};

pub(in crate::screens::ledger) fn details(a: &Address, amounts: Amounts<'_>) -> gtk::Box {
    let body = gtk::Box::new(Vertical, 0);
    let hero = section("");
    hero.add_css_class("ledger-inspector-hero");
    let kind = if a.internal {
        "Change address"
    } else {
        "Receiving address"
    };
    if !a.label.is_empty() {
        hero.append(&wrapped(&a.label, "ledger-inspector-description"));
    }
    hero.append(&identifier(kind, &a.address));
    match QrCode::new(a.address.as_bytes()) {
        Ok(code) => hero.append(&qr(code)),
        Err(_) => hero.append(&wrapped("QR code unavailable", "inspector-note")),
    }
    body.append(&hero);

    let info = section("");
    let (usage, class) = addresses::status(a);
    let badge = label(usage, "ledger-status");
    badge.add_css_class(class);
    badge.set_halign(gtk::Align::Start);
    info.append(&badge);
    info.append(&field("Path", &addresses::path(a)));
    info.append(&field(
        "Created (UTC)",
        &a.created.trim_end_matches('Z').replace('T', " "),
    ));
    if !a.tags.is_empty() {
        info.append(&tags(&a.tags));
    }
    body.append(&info);
    if let Some(b) = &a.balance {
        info.append(&field("Received", &amounts.show(b.received)));
        info.append(&field("Transactions", &b.txs.to_string()));
        let funds = section("Balance");
        funds.append(&wrapped(&amounts.show(b.total), "ledger-inspector-amount"));
        funds.append(&field("Spendable", &amounts.show(b.spendable)));
        funds.append(&field("Confirmed", &amounts.show(b.confirmed)));
        funds.append(&field("Unconfirmed", &amounts.show(b.unconfirmed)));
        funds.append(&field("Coins", &b.coins.to_string()));
        body.append(&funds);
    } else {
        info.append(&wrapped(
            "Sync this network in hw, then refresh to see usage and balances.",
            "inspector-note",
        ));
    }
    body
}

// Keep four blank modules around the code, even in dark mode. Integer
// module sizes keep edges sharp at the inspector's fixed width.
fn qr(code: QrCode) -> gtk::DrawingArea {
    let width = code.width();
    let scale = (192 / (width + 8)).max(1);
    let size = ((width + 8) * scale) as i32;
    let area = gtk::DrawingArea::builder()
        .content_width(size)
        .content_height(size)
        .halign(gtk::Align::Center)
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
