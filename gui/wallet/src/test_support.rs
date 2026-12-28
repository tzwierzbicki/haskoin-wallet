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

/// Six monthly Bitcoin statements from an offline test wallet in Europe/Zurich.
/// The last October receipt and first November payment are one second apart.
/// The February payment matches the payer’s side of a portfolio transfer.
/// The second network has a gap and a one-satoshi receipt.
pub fn monthly_activity() -> crate::state::activity::Activity {
    use crate::state::monthly::{BalancePoint, Month, MonthFigures, Summary};
    let month = |year, month, transactions, incoming, outgoing, fees, closing| Month {
        year,
        month,
        figures: Some(MonthFigures {
            transactions,
            incoming,
            outgoing,
            fees,
            closing,
        }),
    };
    let btc = Summary {
        months: vec![
            month(2023, 9, 1, 50000, 0, 0, 50000),
            month(2023, 10, 4, 100000, 100000, 2000, 50000),
            month(2023, 11, 3, 50000, 100000, 2000, 0),
            month(2023, 12, 3, 100000, 50000, 1000, 50000),
            month(2024, 1, 0, 0, 0, 0, 50000),
            // 40,000 sent + 1,000 fee leaves 9,000 sat.
            month(2024, 2, 1, 0, 41000, 1000, 9000),
        ],
        history: [
            (1693526400, 0),
            (1694332800, 50000),
            (1696147200, 0),
            (1696752000, 50000),
            (1697356800, 0),
            (1698793199, 50000),
            (1698793200, 0),
            (1699084800, 50000),
            (1699430400, 0),
            (1701676800, 50000),
            (1702195200, 0),
            (1703145600, 50000),
            (1709208000, 9000),
            (1709247600, 9000),
        ]
        .into_iter()
        .map(|(time, balance)| BalancePoint { time, balance })
        .collect(),
    };
    let bch = Summary {
        months: vec![
            Month {
                year: 2023,
                month: 12,
                figures: None,
            },
            month(2024, 1, 1, 1, 0, 0, 1),
            month(2024, 2, 0, 0, 0, 0, 1),
        ],
        history: vec![],
    };
    crate::state::activity::Activity {
        monthly: [("btc".into(), btc), ("bch".into(), bch)].into(),
        ..Default::default()
    }
}

pub fn chart_networks() -> [Network; 2] {
    let mut cash = network();
    cash.network = "bch".into();
    cash.balance = Balance {
        total: 1,
        spendable: 1,
        confirmed: 1,
        unconfirmed: 0,
        coins: 1,
    };
    [network(), cash]
}

pub fn directory_portfolio() -> hw_client::Portfolio {
    hw_client::Portfolio {
        wallet: 1,
        portfolio: 2,
        active: true,
        name: "portfolio2".into(),
        description: "Workshop".into(),
        networks: chart_networks().into(),
    }
}

pub fn contacts() -> Vec<hw_client::ContactEntry> {
    init();
    support::FakeHw::serving(&[("contacts --json", support::CONTACTS, 0)])
        .client()
        .contacts()
        .unwrap()
}

pub fn tags() -> Vec<hw_client::TagUsage> {
    init();
    support::FakeHw::serving(&[("tags --json", support::TAGS, 0)])
        .client()
        .tags()
        .unwrap()
}

pub fn activity_links(page: &gtk::Widget, action: &str) -> Vec<(String, String)> {
    widgets::<gtk::Button>(page)
        .into_iter()
        .filter(|b| b.action_name().as_deref() == Some(action))
        .map(|b| {
            b.action_target_value()
                .unwrap()
                .get::<(String, String)>()
                .unwrap()
        })
        .collect()
}
