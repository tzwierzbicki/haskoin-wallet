//! Each read publishes one complete page. Switching tabs drops the previous
//! listing so looking at coins does not keep a large history in memory.

pub mod activity;
mod addresses;
pub mod coins;
pub mod directory;
pub mod monthly;
mod problem;

pub use problem::Problem;

use crate::format::Unit;
use activity::{Activity, Link, Selection};
use coins::Filter;
use directory::{Directory, Match};
use hw_client::{
    Address, Client, Coin, CoinBalance, ContactEntry, Error, Network, Overview, Portfolio,
    TagUsage, Transaction,
};
use std::{collections::BTreeMap, sync::Arc};

#[derive(Default)]
pub struct State {
    pub snapshot: Option<Snapshot>,
    pub monthly: monthly::Cache,
    pub unit: Option<Unit>,
    pub busy: bool,
    pub error: Option<Problem>,
}

pub struct Snapshot {
    pub overview: Overview,
    pub page: Page,
}

pub enum Page {
    Overview(BTreeMap<String, CoinBalance>, Result<Activity, String>),
    Transactions(Network, Arc<[Transaction]>, Option<Target>),
    Contacts(Arc<[ContactEntry]>),
    Tags(Arc<[TagUsage]>),
    Reports(Arc<[TagUsage]>),
    Coins(Network, Arc<[Coin]>, Filter),
    Addresses(Network, Arc<[Address]>),
}

pub enum Target {
    Inspect(Selection),
    Filter(Match),
}

pub enum Message {
    Reports,
    Directory(Directory),
    Related(String, Match),
    Refresh,
    Open(String),
    Coins(String, Filter),
    Addresses(String),
    Pending(String),
    Inspect(Link),
    Overview,
    Unit(Unit),
    Loaded(Result<Snapshot, Problem>),
}

pub enum Effect {
    None,
    Render(Option<monthly::Request>),
    Load(Request),
}

pub enum Request {
    Reports,
    Overview,
    Directory(Directory),
    Network(Scope),
}

pub struct Scope {
    wallet: u64,
    portfolio: u64,
    network: String,
    tab: Tab,
}

enum Tab {
    Transactions,
    Related(Match),
    Pending(String),
    Inspect(Link),
    Coins(Filter),
    Addresses,
}

impl State {
    // A manual sync covers all portfolios, including inactive ones.
    pub fn can_sync(&self) -> bool {
        !self.busy
            && self.error.is_none()
            && self.snapshot.as_ref().is_some_and(|snapshot| {
                let data = &snapshot.overview;
                data.portfolios
                    .iter()
                    .flat_map(|p| &p.networks)
                    .any(|n| !data.offline_networks.contains(&n.network))
            })
    }

    pub fn active(&self) -> Option<&Portfolio> {
        self.snapshot
            .as_ref()?
            .overview
            .portfolios
            .iter()
            .find(|p| p.active)
    }

    pub fn network(&self) -> Option<&str> {
        match &self.snapshot.as_ref()?.page {
            Page::Transactions(n, ..) | Page::Coins(n, ..) | Page::Addresses(n, _) => {
                Some(&n.network)
            }
            Page::Overview(..) | Page::Contacts(_) | Page::Tags(_) | Page::Reports(_) => None,
        }
    }

    pub fn display_unit(&self) -> Unit {
        self.unit.unwrap_or_else(|| {
            self.snapshot
                .as_ref()
                .map(|s| Unit::configured(&s.overview.unit))
                .unwrap_or_default()
        })
    }

    pub fn update(&mut self, message: Message) -> Effect {
        match message {
            Message::Loaded(result) => {
                self.busy = false;
                match result {
                    Ok(snapshot) => {
                        self.error = None;
                        let overview = matches!(snapshot.page, Page::Overview(..));
                        self.snapshot = Some(snapshot);
                        self.monthly = Default::default();
                        if overview {
                            return Effect::Render(self.active().and_then(monthly::Request::new));
                        }
                    }
                    Err(error) => {
                        if self.snapshot.is_some()
                            && matches!(
                                error.reason(),
                                Some(hw_client::Reason::Cancelled | hw_client::Reason::Declined)
                            )
                        {
                            return Effect::None;
                        }
                        self.error = Some(error);
                        if self.snapshot.is_some() {
                            return Effect::None;
                        }
                    }
                }
            }
            _ if self.busy => return Effect::None,
            Message::Reports => return self.start(Request::Reports),
            Message::Overview => return self.start(Request::Overview),
            Message::Directory(dir) => return self.start(Request::Directory(dir)),
            Message::Related(network, filter) => return self.open(network, Tab::Related(filter)),
            Message::Unit(unit) => {
                if self.display_unit() == unit {
                    return Effect::None;
                }
                self.unit = Some(unit);
            }
            Message::Open(network) => return self.open(network, Tab::Transactions),
            Message::Coins(network, filter) => {
                return self.open(network, Tab::Coins(filter));
            }
            Message::Addresses(network) => return self.open(network, Tab::Addresses),
            Message::Inspect(link) => {
                return self.open(link.network.clone(), Tab::Inspect(link));
            }
            Message::Pending(hash) => {
                let Some(network) = self.network() else {
                    return Effect::None;
                };
                return self.open(network.into(), Tab::Pending(hash));
            }
            Message::Refresh => {
                let tab = match self.snapshot.as_ref().map(|s| &s.page) {
                    Some(Page::Reports(_)) => return self.start(Request::Reports),
                    Some(Page::Contacts(_)) => {
                        return self.start(Request::Directory(Directory::Contacts));
                    }
                    Some(Page::Tags(_)) => return self.start(Request::Directory(Directory::Tags)),
                    Some(Page::Addresses(..)) => Tab::Addresses,
                    Some(Page::Coins(_, _, filter)) => Tab::Coins(*filter),
                    _ => Tab::Transactions,
                };
                return match self.network() {
                    Some(network) => self.open(network.into(), tab),
                    None => self.start(Request::Overview),
                };
            }
        }
        Effect::Render(None)
    }

    fn open(&mut self, network: String, tab: Tab) -> Effect {
        let Some(p) = self.active() else {
            return Effect::None;
        };
        self.start(Request::Network(Scope {
            wallet: p.wallet,
            portfolio: p.portfolio,
            network,
            tab,
        }))
    }

    fn start(&mut self, request: Request) -> Effect {
        self.busy = true;
        Effect::Load(request)
    }
}

const CHANGED: &str = "The balances and coin totals disagree. Refresh to read them again.";

impl Request {
    pub fn run(self, client: &Client) -> Result<Snapshot, Problem> {
        let overview = client.overview()?;
        let active = overview.portfolios.iter().find(|p| p.active);
        // Return to the overview if the terminal switched portfolios or hid
        // this network between the click and the read.
        let page = if let Self::Reports = self {
            Page::Reports(client.tags()?.into())
        } else if let Self::Directory(dir) = self {
            dir.read(client)?
        } else if let Self::Network(scope) = self
            && let Some(p) =
                active.filter(|p| p.wallet == scope.wallet && p.portfolio == scope.portfolio)
            && let Some(network) = p.networks.iter().find(|n| {
                n.network == scope.network && (n.synced || matches!(scope.tab, Tab::Addresses))
            })
        {
            match scope.read(client, network) {
                // A terminal may have hidden the network after the portfolio
                // read. Reload the overview once, without reissuing the listing.
                Err(problem) if problem.reason() == Some(hw_client::Reason::HiddenNetwork) => {
                    return Self::Overview.run(client);
                }
                result => result?,
            }
        } else {
            let balances = breakdown(client, active)?;
            let activity = match active.map(|p| Activity::read(client, p)) {
                None => Ok(Activity::default()),
                Some(Err(e @ (Error::ActivePortfolioChanged | Error::PendingChanged))) => {
                    return Err(e.into());
                }
                Some(result) => result.map_err(|e| Problem::from(e).detail()),
            };
            Page::Overview(balances, activity)
        };
        Ok(Snapshot { overview, page })
    }
}

fn breakdown(
    client: &Client,
    active: Option<&Portfolio>,
) -> Result<BTreeMap<String, CoinBalance>, Problem> {
    let Some(p) = active.filter(|p| p.networks.iter().any(|n| n.synced)) else {
        return Ok(BTreeMap::new());
    };
    let balances = client.balances(p.wallet, p.portfolio)?;
    if p.networks
        .iter()
        .filter(|n| n.synced)
        .any(|n| !coins::consistent(n, balances.get(&n.network)))
    {
        return Err(CHANGED.into());
    }
    Ok(balances)
}

impl Scope {
    fn read(self, client: &Client, network: &Network) -> Result<Page, Problem> {
        if let Tab::Addresses = self.tab {
            return self.addresses(client, network);
        }
        if let Tab::Coins(filter) = self.tab {
            let coins = client.coins(self.wallet, self.portfolio, &self.network)?;
            if !coins::complete(network, &coins) {
                return Err(CHANGED.into());
            }
            return Ok(Page::Coins(network.clone(), coins.into(), filter));
        }
        let rows = client.transactions(self.wallet, self.portfolio, &self.network)?;
        let target = match self.tab {
            Tab::Related(filter) => Some(Target::Filter(filter)),
            Tab::Pending(hash) => Some(Target::Inspect(Selection {
                position: pending_position(&rows, &hash)
                    .ok_or("The payment is no longer pending. Refresh the coin list.")?,
                untagged: false,
            })),
            Tab::Inspect(link) => Some(Target::Inspect(
                link.resolve(&rows)
                    .ok_or("This transaction is no longer in the list. Refresh the overview.")?,
            )),
            _ => None,
        };
        Ok(Page::Transactions(network.clone(), rows.into(), target))
    }
}

// hw displays the transaction ID for a signed payment and the unsigned
// hash for a draft. A posted transaction can share the same ID.
fn pending_position(rows: &[Transaction], hash: &str) -> Option<u32> {
    let index = rows.iter().position(|row| {
        row.pending
            .as_ref()
            .is_some_and(|p| p.nosighash == hash || row.txid.as_deref() == Some(hash))
    })?;
    u32::try_from(index).ok()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn sync_is_available_when_only_an_inactive_portfolio_has_a_server() {
        let mut active = crate::test_support::directory_portfolio();
        active.networks.retain(|n| n.network == "btc");
        let other = Portfolio {
            active: false,
            portfolio: 3,
            ..crate::test_support::directory_portfolio()
        };
        let mut state = State::default();
        state.update(Message::Loaded(Ok(Snapshot {
            overview: Overview {
                offline_networks: ["btc".into()].into(),
                unit: "sat".into(),
                portfolios: vec![active, other],
            },
            page: Page::Tags(Default::default()),
        })));
        assert!(state.can_sync());
    }

    #[test]
    fn sync_needs_at_least_one_portfolio_with_an_online_network() {
        for portfolios in [vec![], vec![crate::test_support::directory_portfolio()]] {
            let mut state = State::default();
            state.update(Message::Loaded(Ok(Snapshot {
                overview: Overview {
                    offline_networks: ["btc".into(), "bch".into()].into(),
                    unit: "sat".into(),
                    portfolios,
                },
                page: Page::Tags(Default::default()),
            })));
            assert!(!state.can_sync());
        }
    }

    #[test]
    fn hiding_a_network_during_a_listing_reloads_the_overview_with_the_visible_networks() {
        let fake = crate::test_support::network_hidden_during_read();
        let snapshot = Request::Network(Scope {
            wallet: 1,
            portfolio: 2,
            network: "btc".into(),
            tab: Tab::Addresses,
        })
        .run(&fake.client())
        .unwrap();
        assert!(matches!(snapshot.page, Page::Overview(..)));
        let networks = &snapshot.overview.portfolios[0].networks;
        assert_eq!(networks.len(), 1);
        assert_eq!(networks[0].network, "bch");
    }

    #[test]
    fn cancelling_or_declining_keeps_the_last_view_without_a_warning() {
        let mut state = State::default();
        state.update(Message::Loaded(Ok(Snapshot {
            overview: Overview {
                offline_networks: Default::default(),
                unit: "sat".into(),
                portfolios: vec![],
            },
            page: Page::Tags(Default::default()),
        })));
        for reply in [
            include_str!("../../hw-client/tests/fixtures/reasons/reason-cancelled.json"),
            include_str!("../../hw-client/tests/fixtures/reasons/reason-declined.json"),
        ] {
            state.update(Message::Refresh);
            let error = crate::test_support::startup_problem(reply);
            assert!(matches!(
                state.update(Message::Loaded(Err(error))),
                Effect::None
            ));
            assert!(!state.busy);
            assert!(state.error.is_none());
            assert!(matches!(
                state.snapshot.as_ref().unwrap().page,
                Page::Tags(_)
            ));
        }
    }

    #[test]
    fn a_change_in_pending_payments_invalidates_the_whole_overview() {
        let fake = crate::test_support::support::pending_removed_during_read();
        let result = Request::Overview.run(&fake.client());
        assert_eq!(
            result.err().map(|e| e.detail()).as_deref(),
            Some("Pending payments changed. Refresh to read them again.")
        );
    }

    #[test]
    fn a_failed_refresh_keeps_the_last_successful_view() {
        let mut state = State::default();
        state.update(Message::Refresh);
        state.update(Message::Loaded(Ok(Snapshot {
            overview: Overview {
                offline_networks: Default::default(),
                unit: "bit".into(),
                portfolios: vec![],
            },
            page: Page::Overview(BTreeMap::new(), Ok(Activity::default())),
        })));
        state.update(Message::Refresh);
        assert!(matches!(state.update(Message::Refresh), Effect::None));
        let effect = state.update(Message::Loaded(Err("Read failed".into())));
        assert!(matches!(effect, Effect::None));
        assert_eq!(
            state.error.as_ref().map(Problem::detail).as_deref(),
            Some("Read failed")
        );
        assert!(!state.busy);
        assert_eq!(state.display_unit(), Unit::Bit);
        assert!(state.snapshot.unwrap().overview.portfolios.is_empty());
    }

    #[test]
    fn a_posted_payment_is_never_opened_as_the_holder_of_a_coin() {
        let rows = crate::test_support::support::ledger_rows();
        assert_eq!(
            pending_position(
                &rows,
                "a94ab55b668b0e2b42edd7d2dcead11137f4b8431d6816245da1b004f83836b1"
            ),
            None
        );
    }

    #[test]
    fn an_unsigned_holder_is_found_by_the_unsigned_hash() {
        let rows = crate::test_support::support::ledger_rows();
        assert_eq!(
            pending_position(
                &rows,
                "0000000000000000000000000000000000000000000000000000000000000007"
            ),
            Some(0)
        );
    }

    #[test]
    fn a_signed_holder_is_found_by_the_transaction_id() {
        let mut rows = crate::test_support::support::ledger_rows();
        rows[0].pending.as_mut().unwrap().signed = true;
        rows[0].txid =
            Some("0000000000000000000000000000000000000000000000000000000000000008".into());
        rows.reverse();
        assert_eq!(
            pending_position(
                &rows,
                "0000000000000000000000000000000000000000000000000000000000000008"
            ),
            Some(3)
        );
    }
}
