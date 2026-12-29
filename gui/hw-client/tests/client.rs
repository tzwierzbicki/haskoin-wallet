#![cfg(unix)]

#[path = "client/activity.rs"]
mod activity;
#[path = "client/addresses.rs"]
mod addresses;
#[path = "client/directory.rs"]
mod directory;
#[path = "client/edit.rs"]
mod edit;
#[path = "client/holdings.rs"]
mod holdings;
#[path = "client/last_sync.rs"]
mod last_sync;
#[path = "support/last_sync.rs"]
mod last_sync_support;
#[path = "client/monthly.rs"]
mod monthly;
#[path = "client/reasons.rs"]
mod reasons;
#[path = "client/receive.rs"]
mod receive;
#[path = "support/receive.rs"]
mod receive_support;
#[path = "client/report.rs"]
mod report;
#[path = "support/report.rs"]
mod report_support;
#[path = "client/scope.rs"]
mod scope;
mod support;
#[path = "client/sync_events.rs"]
mod sync_events;
#[path = "support/sync.rs"]
mod sync_support;
#[path = "client/transaction_details.rs"]
mod transaction_details;

use hw_client::{Client, Error};
use std::io;
use support::FakeHw;

const CONFIG_ARGS: &str = "showconfig --unit --host --json";
const PORTFOLIOS_ARGS: &str = "portfolios --json";
const TXS_ARGS: &str = "txs --in-wallet bc560f95 --in-portfolio 2 --network btc --json";
const PENDING_ARGS: &str = "pendingtxs --in-wallet bc560f95 --in-portfolio 2 --network btc --json";

const CONFIG: &str = r#"{
  "type":"showconfig",
  "settings":[{"key":"unit","value":"sat"},{"key":"host-btc","value":"local"},{"key":"host-bch","value":"offline"}]
}"#;

#[test]
fn a_wallet_with_no_portfolios_still_reports_its_unit() {
    let fake = FakeHw::serving(&[
        (
            CONFIG_ARGS,
            r#"{"type":"showconfig","settings":[{"key":"unit","value":"bit"},{"key":"host-btc","value":"offline"}]}"#,
            0,
        ),
        (
            PORTFOLIOS_ARGS,
            r#"{"type":"portfolios","portfolios":[]}"#,
            0,
        ),
    ]);

    let overview = fake.client().overview().unwrap();
    assert_eq!(overview.unit, "bit");
    assert_eq!(
        overview.offline_networks.into_iter().collect::<Vec<_>>(),
        ["btc"]
    );
    assert!(overview.portfolios.is_empty());
}

// Keep shown networks in configuration order and their offline state, without server URLs.
#[test]
fn the_overview_keeps_visible_networks_even_without_a_portfolio() {
    let config = r#"{"type":"showconfig","settings":[{"key":"unit","value":"sat"},{"key":"host-btc","value":"offline"},{"key":"host-bch","value":"https://synthetic.example/server"},{"key":"host-btcreg","value":"local"},{"key":"host-bchreg","value":"none"}]}"#;
    let fake = FakeHw::serving(&[
        (CONFIG_ARGS, config, 0),
        (
            PORTFOLIOS_ARGS,
            r#"{"type":"portfolios","portfolios":[]}"#,
            0,
        ),
    ]);
    let overview = fake.client().overview().unwrap();
    assert_eq!(
        overview
            .offline_networks
            .iter()
            .map(String::as_str)
            .collect::<Vec<_>>(),
        ["btc"]
    );
    assert_eq!(overview.networks, ["btc", "bch", "btcreg"]);
    assert!(!format!("{overview:?}").contains("synthetic.example"));
}

// Host rows must be present, uniquely named and typed strings.
#[test]
fn missing_duplicate_or_malformed_host_settings_are_rejected() {
    for settings in [
        r#"[{"key":"unit","value":"sat"}]"#,
        r#"[{"key":"unit","value":"sat"},{"key":"host-btc","value":"offline"},{"key":"host-btc","value":"local"}]"#,
        r#"[{"key":"unit","value":"sat"},{"key":"host-btc","value":false}]"#,
        r#"[{"key":"unit","value":"sat"},{"key":"host-btc","value":""}]"#,
        r#"[{"key":"unit","value":"sat"},{"key":"host-invalid network","value":"offline"}]"#,
    ] {
        let config = format!(r#"{{"type":"showconfig","settings":{settings}}}"#);
        let fake = FakeHw::serving(&[(CONFIG_ARGS, &config, 0)]);
        assert!(matches!(
            fake.client().overview(),
            Err(Error::InvalidResponse {
                command: "showconfig"
            })
        ));
    }
}

// A visible network must have host information before the overview can name its mode.
#[test]
fn a_shown_network_without_its_host_setting_is_rejected() {
    let config = r#"{"type":"showconfig","settings":[{"key":"unit","value":"sat"},{"key":"host-btc","value":"offline"}]}"#;
    let portfolios = r#"{"type":"portfolios","portfolios":[{"fingerprint":"bc560f95","wallet":1,"portfolio":2,"name":"portfolio2","description":"Test","active":true,"networks":[{"network":"bch","synced":false,"lastsync":null,"addresses":0,"balance":{"total":0,"spendable":0,"coins":0,"confirmed":0,"unconfirmed":0}}]}]}"#;
    let fake = FakeHw::serving(&[(CONFIG_ARGS, config, 0), (PORTFOLIOS_ARGS, portfolios, 0)]);
    assert!(matches!(
        fake.client().overview(),
        Err(Error::InvalidResponse {
            command: "showconfig"
        })
    ));
}

#[test]
fn a_never_synced_network_and_a_synced_zero_balance_stay_distinct() {
    let portfolios = r#"{
      "type":"portfolios",
      "portfolios":[{
        "fingerprint":"bc560f95","wallet":1,"portfolio":2,"name":"portfolio2","description":"Test","active":true,
        "networks":[
          {"network":"btc","synced":false,"lastsync":null,"addresses":1,
           "balance":{"total":0,"spendable":0,"coins":0,"confirmed":0,"unconfirmed":0}},
          {"network":"bch","synced":true,"lastsync":{"time":"2023-11-14T22:30:00Z","block":"0000000000000000000000000000000000000000000000000000000000000000","height":800002,"blocktime":"2023-11-14T22:13:20Z"},"addresses":0,
           "balance":{"total":0,"spendable":0,"coins":0,"confirmed":0,"unconfirmed":0}}
        ]
      }]
    }"#;
    let fake = FakeHw::serving(&[(CONFIG_ARGS, CONFIG, 0), (PORTFOLIOS_ARGS, portfolios, 0)]);

    let overview = fake.client().overview().unwrap();
    assert_eq!(overview.unit, "sat");
    let [portfolio] = overview.portfolios.as_slice() else {
        panic!("Expected one portfolio");
    };
    assert_eq!((portfolio.wallet, portfolio.portfolio), (1, 2));
    assert_eq!(portfolio.description, "Test");
    let [btc, bch] = portfolio.networks.as_slice() else {
        panic!("Expected two networks");
    };
    assert_eq!(
        (&*btc.network, btc.synced, btc.addresses),
        ("btc", false, 1)
    );
    assert_eq!((&*bch.network, bch.synced, bch.addresses), ("bch", true, 0));
    assert_eq!(bch.balance.total, 0);
}

#[test]
fn pending_rows_stay_in_scope_and_history_keeps_the_order_from_hw() {
    let history = r#"{
      "type":"txs",
      "groups":[{"wallet":1,"portfolio":2,"network":"btc","synced":true,"txs":[
        {"network":"btc","type":"outgoing","amount":-400,"txid":"spend","label":"Test spend",
         "time":null,"confirmations":0,"dead":false,"pending":null,"fee":100,"size":200,
         "tags":[{"name":"example","color":null}],"balance":600},
        {"network":"btc","type":"incoming","amount":1000,"txid":"funding","label":"",
         "time":"2026-01-01T10:00:00Z","confirmations":2,"dead":false,"pending":null,
         "fee":60,"size":120,"tags":[],"balance":1000}
      ]}]
    }"#;
    let waiting = r#"{"network":"btc","type":"outgoing","amount":-200,"txid":null,
      "label":"Test draft","time":null,"confirmations":0,"dead":false,"fee":50,"size":100,
      "tags":[],"pending":{"nosighash":"draft","signed":false,"online":false,
      "conflicted":false,"created":null}}"#;
    let pending = format!(
        r#"{{"type":"pendingtxs","txs":[
          {{"wallet":1,"portfolio":2,"network":"btc","tx":{waiting}}}
        ]}}"#
    );
    let fake = FakeHw::serving(&[(TXS_ARGS, history, 0), (PENDING_ARGS, &pending, 0)]);

    let rows = fake
        .client()
        .transactions(support::scope(1, 2), "btc")
        .unwrap();
    let [draft, spend, funding] = rows.as_slice() else {
        panic!("Expected one pending and two history rows");
    };
    assert_eq!(draft.pending.as_ref().unwrap().nosighash, "draft");
    assert_eq!((draft.txid.as_deref(), draft.balance), (None, None));
    assert_eq!((spend.txid.as_deref(), spend.amount), (Some("spend"), -400));
    assert_eq!(spend.direction, "outgoing");
    assert_eq!(spend.tags[0].name, "example");
    // 1000 sat received minus 400 sat spent = 600 sat left.
    assert_eq!(spend.balance, Some(600));
    assert_eq!(funding.txid.as_deref(), Some("funding"));
    assert_eq!(funding.time.as_deref(), Some("2026-01-01T10:00:00Z"));
}

#[test]
fn a_history_group_from_another_portfolio_is_rejected_even_when_empty() {
    let fake = FakeHw::serving(&[
        (PENDING_ARGS, support::PENDING, 0),
        (
            TXS_ARGS,
            r#"{"type":"txs","groups":[{"wallet":1,"portfolio":3,"network":"btc","synced":true,"txs":[]}]}"#,
            0,
        ),
    ]);

    assert!(matches!(
        fake.client().transactions(support::scope(1, 2), "btc"),
        Err(Error::InvalidResponse { command: "txs" })
    ));
}

#[test]
fn a_network_that_lost_sync_cannot_supply_an_empty_ledger() {
    let fake = support::ledger(
        r#"{"type":"txs","groups":[{"wallet":1,"portfolio":2,"network":"btc","synced":false,"txs":[]}]}"#,
        support::PENDING,
    );
    assert!(matches!(
        fake.client().transactions(support::scope(1, 2), "btc"),
        Err(Error::InvalidResponse { command: "txs" })
    ));
}

// Only scoped calls succeed. A probe for the terminal selection fails.
const EMPTY_SCOPED_LISTS: &str = r#"
case "$*" in
  'showconfig --portfolio --json') exit 92;;
  'txs --in-wallet bc560f95 --in-portfolio 2 --network btc --json'|'txs --in-wallet bc560f95 --in-portfolio 2 --network btc --max 3 --json')
    printf '%s\n' '{"type":"txs","groups":[]}';;
  'pendingtxs --in-wallet bc560f95 --in-portfolio 2 --network btc --json'|'pendingtxs --in-wallet bc560f95 --in-portfolio 2 --json')
    printf '%s\n' '{"type":"pendingtxs","txs":[]}';;
  'coins --in-wallet bc560f95 --in-portfolio 2 --network btc --json')
    printf '%s\n' '{"type":"coins","groups":[]}';;
  'addresses --in-wallet bc560f95 --in-portfolio 2 --network btc --json')
    printf '%s\n' '{"type":"addresses","groups":[]}';;
  'balances --in-wallet bc560f95 --in-portfolio 2 --json')
    printf '%s\n' '{"type":"balances","groups":[]}';;
  'activity --in-wallet bc560f95 --in-portfolio 2 --json')
    printf '%s\n' '{"type":"activity","groups":[]}';;
  *) exit 91;;
esac
"#;

#[test]
fn an_empty_scoped_ledger_does_not_probe_the_terminal_selection() {
    let fake = FakeHw::new(EMPTY_SCOPED_LISTS);
    assert!(
        fake.client()
            .transactions(support::scope(1, 2), "btc")
            .unwrap()
            .is_empty()
    );
}

#[test]
fn a_nonzero_exit_cannot_turn_valid_json_into_a_success() {
    let fake = FakeHw::serving(&[(CONFIG_ARGS, CONFIG, 2)]);

    assert!(matches!(
        fake.client().overview(),
        Err(Error::Exit {
            command: "showconfig",
            code: Some(2),
        })
    ));
}

#[test]
fn a_failed_command_reports_a_safe_error() {
    let fake = FakeHw::new(
        r#"
printf '%s\n' 'stderr fixture details' >&2
printf '%s\n' '{"type":"error","error":"JSON fixture details"}'
exit 1
"#,
    );

    let error = fake.client().overview().unwrap_err();
    assert_eq!(error.to_string(), "hw showconfig reported an error.");
    assert_eq!(format!("{error:?}"), "Command { command: \"showconfig\" }");
}

#[test]
fn overview_settings_do_not_need_the_terminal_selection() {
    let fake = FakeHw::serving(&[
        (
            CONFIG_ARGS,
            r#"{"type":"showconfig","settings":[{"key":"unit","value":"sat"},{"key":"host-btc","value":"offline"}]}"#,
            0,
        ),
        (
            PORTFOLIOS_ARGS,
            r#"{"type":"portfolios","portfolios":[]}"#,
            0,
        ),
    ]);
    assert_eq!(fake.client().overview().unwrap().unit, "sat");
}

#[test]
fn empty_stdout_is_a_response_error_on_successful_exit() {
    let fake = FakeHw::new("exit 0");

    assert!(matches!(
        fake.client().overview(),
        Err(Error::InvalidResponse {
            command: "showconfig"
        })
    ));
}

#[test]
fn a_missing_executable_is_a_process_error() {
    let fake = FakeHw::new("exit 0");
    let client = Client::new(fake.directory.join("missing"));

    assert!(matches!(
        client.overview(),
        Err(Error::Process {
            command: "showconfig",
            kind: io::ErrorKind::NotFound,
        })
    ));
}

#[test]
fn an_empty_listing_of_another_type_is_not_a_transaction_history() {
    let fake = support::ledger(r#"{"groups":[],"type":"coins"}"#, support::PENDING);
    assert!(matches!(
        fake.client().transactions(support::scope(1, 2), "btc"),
        Err(Error::InvalidResponse { command: "txs" })
    ));
}

#[test]
fn a_history_command_error_is_distinct_from_an_invalid_listing() {
    let fake = FakeHw::serving(&[
        (PENDING_ARGS, support::PENDING, 0),
        (TXS_ARGS, r#"{"error":"private detail","type":"error"}"#, 1),
    ]);
    assert!(matches!(
        fake.client().transactions(support::scope(1, 2), "btc"),
        Err(Error::Command { command: "txs", .. })
    ));
}
