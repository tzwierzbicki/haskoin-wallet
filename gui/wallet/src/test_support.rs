//! Exercise the real GTK widgets with the same synthetic CLI as the client.

#[path = "../../hw-client/tests/support/mod.rs"]
pub mod support;

use adw::prelude::*;
use hw_client::{Balance, Network, Transaction};
use std::sync::Arc;
use std::sync::Once;

pub fn network() -> Network {
    Network {
        network: "btc".into(),
        synced: true,
        balance: Balance {
            total: 9000,
            spendable: 7000,
            coins: 2,
            confirmed: 9000,
            unconfirmed: 0,
        },
        addresses: 2,
    }
}

pub fn funded_network() -> Network {
    Network {
        balance: Balance {
            total: 59000,
            spendable: 7000,
            coins: 3,
            confirmed: 52000,
            unconfirmed: 7000,
        },
        ..network()
    }
}

pub fn ledger_rows() -> Arc<[Transaction]> {
    init();
    support::ledger_rows().into()
}

pub fn init() {
    static INIT: Once = Once::new();
    INIT.call_once(|| {
        adw::init().unwrap();
        crate::load_style();
    });
}

/// Visit descendants in display order, including content below the fold.
pub fn widgets<T: IsA<gtk::Widget>>(root: &impl IsA<gtk::Widget>) -> Vec<T> {
    fn visit<T: IsA<gtk::Widget>>(widget: &gtk::Widget, items: &mut Vec<T>) {
        if let Some(item) = widget.downcast_ref::<T>() {
            items.push(item.clone());
        }
        let mut next = widget.first_child();
        while let Some(child) = next {
            visit(&child, items);
            next = child.next_sibling();
        }
    }
    let mut items = Vec::new();
    visit(root.as_ref(), &mut items);
    items
}

pub fn labels(root: &impl IsA<gtk::Widget>) -> Vec<String> {
    widgets::<gtk::Label>(root)
        .iter()
        .map(|label| label.text().into())
        .collect()
}
