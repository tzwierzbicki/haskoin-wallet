//! Exercise the real GTK widgets with the same synthetic CLI as the client.
pub mod edit;
pub mod receive;
pub mod sync;

#[path = "../../hw-client/tests/support/mod.rs"]
pub mod support;

use adw::prelude::*;
use hw_client::{Balance, Network, Transaction};
use std::sync::Arc;
use std::sync::Once;

pub fn network() -> Network {
    Network {
        network: "btc".into(),
        accounts: vec!["bip44".into(), "bip84".into()],
        synced: true,
        last_sync: Some(hw_client::LastSync {
            time: "2023-11-14T22:30:00Z".into(),
            block: "0000000000000000000000000000000000000000000000000000000000000001".into(),
            height: 800002,
            block_time: "2023-11-14T22:13:20Z".into(),
        }),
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
pub fn monthly_activity() -> std::collections::BTreeMap<String, hw_client::Summary> {
    use hw_client::{BalancePoint, Month, MonthFigures, Summary, Unconfirmed};
    let month = |year, month, transactions, incoming, outgoing, fees, closing| Month {
        year,
        month,
        partial: false,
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
        balances: [
            ("2023-09-10", 50000),
            ("2023-10-01", 0),
            ("2023-10-08", 50000),
            ("2023-10-15", 0),
            ("2023-10-31", 50000),
            ("2023-11-01", 0),
            ("2023-11-04", 50000),
            ("2023-11-08", 0),
            ("2023-12-04", 50000),
            ("2023-12-10", 0),
            ("2023-12-21", 50000),
            ("2024-02-29", 9000),
        ]
        .into_iter()
        .map(|(day, balance)| BalancePoint {
            day: day.parse().unwrap(),
            balance,
        })
        .collect(),
        through: "2024-03-01".parse().unwrap(),
        unconfirmed: Unconfirmed {
            count: 0,
            amount: 0,
        },
    };
    let bch = Summary {
        months: vec![
            Month {
                year: 2023,
                month: 12,
                figures: None,
                partial: false,
            },
            month(2024, 1, 1, 1, 0, 0, 1),
            month(2024, 2, 0, 0, 0, 0, 1),
        ],
        balances: vec![BalancePoint {
            day: "2024-01-01".parse().unwrap(),
            balance: 1,
        }],
        through: "2024-03-01".parse().unwrap(),
        unconfirmed: Unconfirmed {
            count: 0,
            amount: 0,
        },
    };
    [("btc".into(), btc), ("bch".into(), bch)].into()
}

pub fn chart_networks() -> [Network; 2] {
    let mut cash = network();
    cash.network = "bch".into();
    cash.accounts = vec!["bip44".into()];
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
        fingerprint: 0xbc560f95,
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

/// Decode the statement examples with the same scoped command as the overview.
pub fn statement(reply: &str, portfolio: u64) -> hw_client::Summary {
    support::monthly(reply, portfolio)
        .client()
        .monthly(support::scope(0, portfolio), &["btc"])
        .unwrap()
        .remove("btc")
        .unwrap()
}

/// A binary export. A second invocation would fail.
pub fn report_writer() -> support::FakeHw {
    support::FakeHw::new(
        r#"if [ -e "$0.done" ]; then exit 1; fi
        touch "$0.done"
        printf 'a\000b\n' > "$2"
        printf '{"type":"file","file":"%s"}' "$2""#,
    )
}

/// One failing command, including the exit status of a JSON refusal.
pub fn refusal(reply: &str) -> support::FakeHw {
    support::FakeHw::new(&format!("cat <<'REPLY'\n{reply}\nREPLY\nexit 1"))
}

pub fn startup_problem(reply: &str) -> crate::state::Problem {
    crate::state::Request::overview()
        .run(&refusal(reply).client())
        .err()
        .expect("startup should have failed")
}

/// Two wallets with the same portfolio index. The terminal stays on wallet0.
/// Replacing wallet1 keeps its numbers, but gives it a different fingerprint.
pub fn portfolio_choices() -> support::FakeHw {
    support::FakeHw::new(
        r#"
case "$*" in
  'showconfig --unit --host --json')
    echo '{"type":"showconfig","settings":[{"key":"unit","value":"sat"},{"key":"host-btc","value":"offline"}]}';;
  'portfolios --json')
    fingerprint=000000ab
    if test -f "$0.replaced"; then fingerprint=000000cd; fi
    printf '{"type":"portfolios","portfolios":[{"fingerprint":"bc560f95","wallet":0,"portfolio":0,"name":"First","description":"","active":true,"networks":[]},{"fingerprint":"%s","wallet":1,"portfolio":0,"name":"Second","description":"Workshop","active":false,"networks":[]}]}' "$fingerprint";;
  *) exit 91;;
esac"#,
    )
}

/// The terminal hides BTC just as the address listing starts. A second
/// attempt at that listing would fail even after reading the new settings.
pub fn network_hidden_during_read() -> support::FakeHw {
    support::FakeHw::new(
        r#"
net=btc
if test -f "$0.hidden"; then net=bch; fi
case "$*" in
  'showconfig --unit --host --json')
    printf '{"type":"showconfig","settings":[{"key":"unit","value":"sat"},{"key":"host-%s","value":"offline"}]}' "$net";;
  'portfolios --json')
    printf '{"type":"portfolios","portfolios":[{"fingerprint":"bc560f95","wallet":1,"portfolio":2,"name":"portfolio2","description":"","active":true,"networks":[{"network":"%s","synced":false,"lastsync":null,"addresses":0,"balance":{"total":0,"spendable":0,"coins":0,"confirmed":0,"unconfirmed":0}}]}]}' "$net";;
  'addresses --in-wallet bc560f95 --in-portfolio 2 --network btc --json')
    if test -f "$0.hidden"; then exit 91; fi
    touch "$0.hidden"
    echo '{"type":"error","reason":"hiddennetwork","error":"The network btc is hidden."}'
    exit 1;;
  *) exit 91;;
esac"#,
    )
}

/// Inspect the result even before the dialog is mounted, without including
/// any buttons added by the Adwaita header.
pub fn sync_dialog(exit: i32, answer: &[u8]) -> (adw::Dialog, gtk::Widget) {
    init();
    let result = hw_client::SyncResult::decode(Some(exit), answer).unwrap();
    let (dialog, _) = crate::screens::sync::results(&result, &[]);
    let toolbar = dialog
        .child()
        .unwrap()
        .downcast::<adw::ToolbarView>()
        .unwrap();
    (dialog, toolbar.content().unwrap())
}

/// The first scan consent question of the exact events-two-questions capture.
pub fn scan_question() -> hw_client::ScanQuestion {
    hw_client::ScanQuestion {
        id: 1,
        wallet: 0,
        portfolio: 0,
        network: "btc".into(),
        account_type: "bip44".into(),
        derivation: "/44'/0'/0'".into(),
        internal: false,
        discovered: 1000,
        context: vec![
            "The store reports used addresses as far as 1000 on the receiving chain of the bip44 account of portfolio0 on btc, and more beyond.".into(),
            "A store that lies can report this without end.".into(),
            "If the report is right for this wallet, answer yes. A no stops here, and nothing of what was found is kept.".into(),
        ],
        question: "Keep looking?".into(),
    }
}

/// The selected portfolio disappears between the portfolio and address reads.
/// The terminal's other wallet must never receive the address request.
pub fn portfolio_missing_during_read() -> support::FakeHw {
    support::FakeHw::new(
        r#"
case "$*" in
  'showconfig --unit --host --json')
    echo '{"type":"showconfig","settings":[{"key":"unit","value":"btc"},{"key":"host-btc","value":"offline"}]}';;
  'portfolios --json')
    selected=',{"fingerprint":"bc560f95","wallet":1,"portfolio":2,"name":"portfolio2","description":"","active":false,"networks":[{"network":"btc","synced":false,"lastsync":null,"addresses":1,"balance":{"total":0,"spendable":0,"coins":0,"confirmed":0,"unconfirmed":0}}]}'
    if test -f "$0.deleted"; then selected=''; fi
    printf '{"type":"portfolios","portfolios":[{"fingerprint":"4435aa1c","wallet":0,"portfolio":0,"name":"portfolio0","description":"","active":true,"networks":[]}%s]}' "$selected";;
  'addresses --in-wallet bc560f95 --in-portfolio 2 --network btc --json')
    touch "$0.deleted"
    echo '{"type":"error","reason":"unknownportfolio","error":"The wallet has no portfolio2."}'
    exit 1;;
  *) exit 91;;
esac"#,
    )
}
