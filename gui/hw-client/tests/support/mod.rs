use std::fs;
use std::io;
use std::os::unix::fs::{DirBuilderExt, PermissionsExt};
use std::path::PathBuf;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Mutex, MutexGuard};

use hw_client::Client;

// Another test can fork while a script is being written and inherit its
// open descriptor until exec. Linux then refuses to run that script with
// ETXTBSY. Keep writes and launches of the fixtures in separate lifetimes.
static FIXTURE: Mutex<()> = Mutex::new(());

pub struct FakeHw {
    _guard: MutexGuard<'static, ()>,
    pub directory: PathBuf,
}

impl FakeHw {
    pub fn new(script: &str) -> Self {
        let guard = FIXTURE.lock().unwrap_or_else(|e| e.into_inner());
        static NEXT: AtomicUsize = AtomicUsize::new(0);
        let directory = loop {
            let directory = std::env::temp_dir().join(format!(
                "hw-client-{}-{}",
                std::process::id(),
                NEXT.fetch_add(1, Ordering::Relaxed)
            ));
            match fs::DirBuilder::new().mode(0o700).create(&directory) {
                Ok(()) => break directory,
                Err(error) if error.kind() == io::ErrorKind::AlreadyExists => continue,
                Err(error) => panic!("Could not create fixture directory: {error}"),
            }
        };
        let fake = Self {
            directory,
            _guard: guard,
        };
        let executable = fake.directory.join("hw fixture");
        fs::write(&executable, format!("#!/bin/sh\n{script}\n")).unwrap();
        fs::set_permissions(executable, fs::Permissions::from_mode(0o700)).unwrap();
        fake
    }

    pub fn serving(replies: &[(&str, &str, i32)]) -> Self {
        let mut script = String::from("if read -r line; then exit 90; fi\ncase \"$*\" in\n");
        for (args, json, status) in replies {
            script.push_str(&format!(
                "'{args}')\ncat <<'REPLY'\n{json}\nREPLY\nexit {status};;\n"
            ));
        }
        script.push_str("*) exit 91;;\nesac");
        Self::new(&script)
    }

    pub fn client(&self) -> Client {
        Client::new(self.directory.join("hw fixture"))
    }
}

impl Drop for FakeHw {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.directory);
    }
}

pub const ACTIVE_ARGS: &str = "showconfig --portfolio --json";
pub const CONTACTS: &str = include_str!("../fixtures/contacts.json");
pub const TAGS: &str = include_str!("../fixtures/tags.json");
pub const ACTIVE: &str =
    r#"{"type":"showconfig","settings":[],"activeportfolio":{"wallet":1,"portfolio":2}}"#;

pub const MONTHLY_ARGS: &str = "activity --json";
pub const FUNDED_ACTIVITY: &str = include_str!("../fixtures/activity-funded.json");
pub const UNSYNCED_ACTIVITY: &str = include_str!("../fixtures/activity-not-synced.json");
pub const BEHIND_ACTIVITY: &str = include_str!("../fixtures/activity-portfolio-behind.json");
pub const TRANSFER_PAYER: &str = include_str!("../fixtures/activity-transfer-payer.json");
pub const TRANSFER_RECEIVER: &str = include_str!("../fixtures/activity-transfer-receiver.json");

pub fn monthly(reply: &str, portfolio: u64) -> FakeHw {
    let active = format!(
        r#"{{"type":"showconfig","settings":[],"activeportfolio":{{"wallet":0,"portfolio":{portfolio}}}}}"#
    );
    FakeHw::serving(&[(ACTIVE_ARGS, &active, 0), (MONTHLY_ARGS, reply, 0)])
}

pub const HISTORY: &str = include_str!("../fixtures/txs.json");
pub const PENDING: &str = include_str!("../fixtures/pendingtxs.json");

pub fn ledger(history: &str, pending: &str) -> FakeHw {
    FakeHw::serving(&[
        (ACTIVE_ARGS, ACTIVE, 0),
        ("txs --network btc --json", history, 0),
        ("pendingtxs --network btc --json", pending, 0),
    ])
}

pub fn ledger_rows() -> Vec<hw_client::Transaction> {
    ledger(HISTORY, PENDING)
        .client()
        .transactions(1, 2, "btc")
        .unwrap()
}

pub const BALANCES: &str = include_str!("../fixtures/balances.json");
pub const COINS: &str = include_str!("../fixtures/coins.json");

pub fn holdings(balances: &str, coins: &str) -> FakeHw {
    FakeHw::serving(&[
        (ACTIVE_ARGS, ACTIVE, 0),
        ("balances --json", balances, 0),
        ("coins --network btc --json", coins, 0),
    ])
}

pub fn coin_rows() -> Vec<hw_client::Coin> {
    holdings(BALANCES, COINS)
        .client()
        .coins(1, 2, "btc")
        .unwrap()
}

pub fn balances() -> std::collections::BTreeMap<String, hw_client::CoinBalance> {
    holdings(BALANCES, COINS).client().balances(1, 2).unwrap()
}

pub const RECEIVING: &str = include_str!("../fixtures/addresses.json");
pub const CHANGE: &str = include_str!("../fixtures/change.json");
pub const UNSYNCED_ADDRESSES: &str = include_str!("../fixtures/unsynced-addresses.json");

pub fn addresses(receiving: &str, change: &str) -> FakeHw {
    FakeHw::serving(&[
        (ACTIVE_ARGS, ACTIVE, 0),
        ("addresses --network btc --json", receiving, 0),
        ("addresses --network btc --change --json", change, 0),
    ])
}

pub fn address_rows(change: bool) -> Vec<hw_client::Address> {
    addresses(RECEIVING, CHANGE)
        .client()
        .addresses(1, 2, "btc", change)
        .unwrap()
}

pub fn unsynced_addresses() -> Vec<hw_client::Address> {
    addresses(UNSYNCED_ADDRESSES, r#"{"type":"addresses","groups":[]}"#)
        .client()
        .addresses(1, 2, "btc", false)
        .unwrap()
}

// A pending payment disappears as soon as hw has read the old history.
pub fn pending_removed_during_read() -> FakeHw {
    FakeHw::new(&format!(
        r#"
case "$*" in
  '{ACTIVE_ARGS}') echo '{ACTIVE}';;
  'showconfig --unit --portfolio --host --json')
    echo '{{"type":"showconfig","settings":[{{"key":"unit","value":"sat"}},{{"key":"host-btc","value":"offline"}}],"activeportfolio":{{"wallet":1,"portfolio":2}}}}';;
  'portfolios --json')
    echo '{{"type":"portfolios","portfolios":[{{
      "wallet":1,"portfolio":2,"name":"portfolio2","description":"Test","active":true,
      "networks":[{{"network":"btc","synced":true,"lastsync":{{"time":"2023-11-14T22:30:00Z","block":"0000000000000000000000000000000000000000000000000000000000000000","height":800002,"blocktime":"2023-11-14T22:13:20Z"}},"addresses":2,
        "balance":{{"total":59000,"spendable":7000,"coins":3,"confirmed":52000,"unconfirmed":7000}}}}]
    }}]}}';;
  'balances --json') echo '{BALANCES}';;
  'txs --network btc --json'|'txs --network btc --max 6 --json')
    touch "$0.removed"
    echo '{HISTORY}';;
  'pendingtxs --network btc --json'|'pendingtxs --json')
    if test -f "$0.removed"; then
      echo '{{"type":"pendingtxs","txs":[]}}'
    else
      echo '{PENDING}'
    fi;;
  *) exit 91;;
esac
"#
    ))
}
