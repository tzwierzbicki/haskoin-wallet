//! Each read publishes one complete page. Switching tabs drops the previous
//! listing so looking at coins does not keep a large history in memory.

pub mod activity;
mod addresses;
pub mod coins;
pub mod directory;
pub mod monthly;
mod problem;

pub use addresses::TagLocks;
pub use problem::Problem;

use crate::format::Unit;
use activity::{Activity, Link, Selection};
use coins::Filter;
use directory::{Directory, Match, Source};
use hw_client::{
    Address, Client, Coin, CoinBalance, ContactEntry, Error, Network, Overview, Portfolio,
    PortfolioScope, Reason, TagUsage, Transaction,
};
use std::{collections::BTreeMap, sync::Arc};

type PortfolioKey = (u32, u64);

#[derive(Default)]
pub struct State {
    pub snapshot: Option<Snapshot>,
    pub monthly: monthly::Cache,
    pub unit: Option<Unit>,
    pub error: Option<Problem>,
    selection: Option<PortfolioKey>,
    load: Option<Request>,
    next_read: u64,
    sync: SyncState,
    monthly_retried: bool,
}

#[derive(Default)]
enum SyncState {
    #[default]
    Idle,
    Running,
    AwaitingRead,
}

pub struct Snapshot {
    pub overview: Overview,
    pub page: Page,
}

pub enum Page {
    Overview(BTreeMap<String, CoinBalance>, Result<Activity, String>),
    Transactions(Network, Arc<[Transaction]>, Option<Target>, TagLocks),
    Contacts(Arc<[ContactEntry]>),
    Tags(Arc<[TagUsage]>),
    Reports(Arc<[TagUsage]>),
    Coins(Network, Arc<[Coin]>, Filter, TagLocks),
    Addresses(Network, Arc<[Address]>, TagLocks),
}

pub enum Target {
    Inspect(Selection),
    Filter(Match),
}

pub enum Message {
    Reports,
    Directory(Directory),
    Source(String, Source),
    Related(String, Match),
    Refresh,
    Open(String),
    Coins(String, Filter),
    Addresses(String),
    Pending(String),
    Inspect(Link),
    Overview,
    Select(PortfolioScope),
    Unit(Unit),
    Loaded(u64, Result<Box<Loaded>, Problem>),
    MonthlyPortfolioMissing,
    SyncFinished,
}

pub enum Effect {
    None,
    Render(Option<monthly::Request>),
    InspectSource(u32),
    Load(Request),
}

#[derive(Clone)]
pub struct Request {
    id: u64,
    selection: Option<PortfolioKey>,
    page: Requested,
}

pub struct Loaded {
    source: Option<u32>,
    snapshot: Snapshot,
    selection: Option<PortfolioKey>,
}

impl Loaded {
    /// A record edit normally leaves the portfolio chooser and navigation
    /// unchanged. A concurrent change to balances or portfolio identity may not.
    pub fn keeps_navigation(&self, state: &State) -> bool {
        let Some(old) = &state.snapshot else {
            return false;
        };
        old.overview == self.snapshot.overview
            && std::mem::discriminant(&old.page) == std::mem::discriminant(&self.snapshot.page)
            && old.page.network() == self.snapshot.page.network()
    }
}

impl Page {
    fn network(&self) -> Option<&str> {
        match self {
            Self::Transactions(n, ..) | Self::Coins(n, ..) | Self::Addresses(n, ..) => {
                Some(&n.network)
            }
            Self::Overview(..) | Self::Contacts(_) | Self::Tags(_) | Self::Reports(_) => None,
        }
    }
}

#[derive(Clone)]
enum Requested {
    Reports,
    Overview,
    Directory(Directory),
    Source(String, Source),
    Network(String, Tab),
}

#[derive(Clone)]
enum Tab {
    Transactions,
    Related(Match),
    Pending(String),
    Inspect(Link),
    Coins(Filter),
    Addresses,
}

impl State {
    pub fn with_selection(selection: Option<(u32, u64)>) -> Self {
        Self {
            selection,
            ..Self::default()
        }
    }

    pub fn selection(&self) -> Option<(u32, u64)> {
        self.selection
    }

    pub fn reading(&self) -> bool {
        self.load.is_some()
    }

    pub fn begin_sync(&mut self) -> bool {
        if !self.can_sync() {
            return false;
        }
        self.sync = SyncState::Running;
        true
    }

    // A database can have contacts and tags before it has a portfolio.
    pub fn can_edit(&self) -> bool {
        !self.reading()
            && matches!(self.sync, SyncState::Idle)
            && self.error.is_none()
            && self.snapshot.is_some()
    }

    // Offline accounts can receive too. Avoid opening a second writer
    // while this window's sync may be waiting for a scan decision.
    pub fn can_receive(&self) -> bool {
        self.can_edit()
            && matches!(self.snapshot.as_ref().map(|s| &s.page),
                Some(Page::Addresses(network, ..)) if !network.accounts.is_empty())
    }

    // A manual sync covers all portfolios, including inactive ones.
    pub fn can_sync(&self) -> bool {
        self.can_edit()
            && self.snapshot.as_ref().is_some_and(|snapshot| {
                let data = &snapshot.overview;
                data.portfolios
                    .iter()
                    .flat_map(|p| &p.networks)
                    .any(|n| !data.offline_networks.contains(&n.network))
            })
    }

    pub fn tag_directory(&self) -> &[TagUsage] {
        match self.snapshot.as_ref().map(|s| &s.page) {
            Some(Page::Tags(rows)) => rows,
            _ => &[],
        }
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
        self.snapshot.as_ref()?.page.network()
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
            Message::Loaded(id, result) => {
                if self.load.as_ref().is_none_or(|request| request.id != id) {
                    return Effect::None;
                }
                let request = self.load.take().expect("the matching read");
                if matches!(self.sync, SyncState::AwaitingRead) {
                    self.sync = SyncState::Idle;
                    return self.start_for(request.page, request.selection);
                }
                match result {
                    Ok(loaded) => {
                        let Loaded {
                            source,
                            snapshot,
                            selection,
                        } = *loaded;
                        self.error = None;
                        let overview = matches!(snapshot.page, Page::Overview(..));
                        self.selection = selection;
                        self.snapshot = Some(snapshot);
                        self.monthly = Default::default();
                        if let Some(position) = source {
                            return Effect::InspectSource(position);
                        }
                        if overview {
                            return Effect::Render(self.active().and_then(monthly::Request::new));
                        }
                    }
                    Err(error) => {
                        if self.snapshot.is_some()
                            && matches!(error.reason(), Some(Reason::Cancelled | Reason::Declined))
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
            Message::Select(scope) => return self.select((scope.fingerprint, scope.portfolio)),
            Message::MonthlyPortfolioMissing => {
                if self.reading() || self.monthly_retried {
                    return Effect::None;
                }
                self.monthly_retried = true;
                return self.start_for(Requested::Overview, self.selection);
            }
            Message::SyncFinished => {
                if !matches!(self.sync, SyncState::Running) {
                    return Effect::None;
                }
                // Pending chart reads hold a weak reference to this cache.
                if self.monthly.get().is_none() {
                    self.monthly = Default::default();
                }
                if self.reading() {
                    // The pending read may have started before the last commit.
                    self.sync = SyncState::AwaitingRead;
                    return Effect::None;
                }
                self.sync = SyncState::Idle;
                return self.refresh();
            }
            _ if self.reading() => return Effect::None,
            Message::Reports => return self.start(Requested::Reports),
            Message::Overview => return self.start(Requested::Overview),
            Message::Directory(dir) => return self.start(Requested::Directory(dir)),
            Message::Source(network, source) => {
                if self.network() != Some(&network) {
                    return Effect::None;
                }
                return self.start(Requested::Source(network, source));
            }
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
            Message::Refresh => return self.refresh(),
        }
        Effect::Render(None)
    }

    fn refresh(&mut self) -> Effect {
        let tab = match self.snapshot.as_ref().map(|s| &s.page) {
            Some(Page::Reports(_)) => return self.start(Requested::Reports),
            Some(Page::Contacts(_)) => {
                return self.start(Requested::Directory(Directory::Contacts));
            }
            Some(Page::Tags(_)) => return self.start(Requested::Directory(Directory::Tags)),
            Some(Page::Addresses(..)) => Tab::Addresses,
            Some(Page::Coins(_, _, filter, _)) => Tab::Coins(*filter),
            _ => Tab::Transactions,
        };
        match self.network() {
            Some(network) => self.open(network.into(), tab),
            None => self.start(Requested::Overview),
        }
    }

    fn open(&mut self, network: String, tab: Tab) -> Effect {
        if self.active().is_none() {
            return Effect::None;
        }
        self.start(Requested::Network(network, tab))
    }

    fn select(&mut self, key: PortfolioKey) -> Effect {
        if self.load.as_ref().map_or(self.selection, |r| r.selection) == Some(key)
            || self.snapshot.as_ref().is_none_or(|snapshot| {
                !snapshot
                    .overview
                    .portfolios
                    .iter()
                    .any(|p| portfolio_key(p) == key)
            })
        {
            return Effect::None;
        }
        // From this point the new read starts after any completed sync.
        if matches!(self.sync, SyncState::AwaitingRead) {
            self.sync = SyncState::Idle;
        }
        self.monthly_retried = false;
        self.start_for(Requested::Overview, Some(key))
    }

    fn start(&mut self, page: Requested) -> Effect {
        self.monthly_retried = false;
        self.start_for(page, self.selection)
    }

    fn start_for(&mut self, page: Requested, selection: Option<PortfolioKey>) -> Effect {
        self.next_read += 1;
        let request = Request {
            id: self.next_read,
            selection,
            page,
        };
        self.load = Some(request.clone());
        Effect::Load(request)
    }
}

const CHANGED: &str = "The balances and coin totals disagree. Refresh to read them again.";

impl Request {
    #[cfg(test)]
    pub fn overview() -> Self {
        Self {
            id: 0,
            selection: None,
            page: Requested::Overview,
        }
    }

    pub fn id(&self) -> u64 {
        self.id
    }

    pub fn run(self, client: &Client) -> Result<Box<Loaded>, Problem> {
        let overview = client.overview()?;
        let selection = self.selection.or_else(|| {
            overview
                .portfolios
                .iter()
                .find(|p| p.active)
                .map(portfolio_key)
        });
        match self.page.load(client, overview, selection) {
            Err(problem) => {
                let page = match problem.reason() {
                    Some(Reason::UnknownPortfolio) => self.page,
                    Some(Reason::HiddenNetwork) => Requested::Overview,
                    _ => return Err(problem),
                };
                // Reconcile a concurrent deletion or network change once.
                // Even the first read keeps its original fingerprint.
                page.load(client, client.overview()?, selection)
            }
            result => result,
        }
    }
}

fn portfolio_key(portfolio: &Portfolio) -> PortfolioKey {
    (portfolio.fingerprint, portfolio.portfolio)
}

impl Requested {
    fn load(
        &self,
        client: &Client,
        mut overview: Overview,
        selection: Option<PortfolioKey>,
    ) -> Result<Box<Loaded>, Problem> {
        for p in &mut overview.portfolios {
            p.active = Some(portfolio_key(p)) == selection;
        }
        let active = overview.portfolios.iter().find(|p| p.active);
        let page = match self {
            Self::Reports => Page::Reports(client.tags()?.into()),
            Self::Directory(dir) => dir.read(client)?,
            Self::Source(network, source) => {
                let request = match source {
                    Source::Contact(_) => Self::Directory(Directory::Contacts),
                    Source::Address(_) => Self::Network(network.clone(), Tab::Addresses),
                };
                let mut loaded = request.load(client, overview, selection)?;
                loaded.source = source.position(network, &loaded.snapshot.page)?;
                return Ok(loaded);
            }
            Self::Network(name, tab) => {
                if let Some((p, network)) = active.and_then(|p| {
                    p.networks
                        .iter()
                        .find(|n| n.network == *name && (n.synced || matches!(tab, Tab::Addresses)))
                        .map(|network| (p, network))
                }) {
                    tab.read(client, p.into(), network)?
                } else {
                    overview_page(client, active)?
                }
            }
            Self::Overview => overview_page(client, active)?,
        };
        Ok(Box::new(Loaded {
            source: None,
            snapshot: Snapshot { overview, page },
            selection,
        }))
    }
}

fn overview_page(client: &Client, active: Option<&Portfolio>) -> Result<Page, Problem> {
    let balances = breakdown(client, active)?;
    let activity = match active.map(|p| Activity::read(client, p)) {
        None => Ok(Activity::default()),
        Some(Err(error))
            if matches!(error, Error::PendingChanged)
                || matches!(
                    error.reason(),
                    Some(Reason::UnknownPortfolio | Reason::NotInPortfolio)
                ) =>
        {
            return Err(error.into());
        }
        Some(result) => result.map_err(|e| Problem::from(e).detail()),
    };
    Ok(Page::Overview(balances, activity))
}

fn breakdown(
    client: &Client,
    active: Option<&Portfolio>,
) -> Result<BTreeMap<String, CoinBalance>, Problem> {
    let Some(p) = active.filter(|p| p.networks.iter().any(|n| n.synced)) else {
        return Ok(BTreeMap::new());
    };
    let balances = client.balances(p.into())?;
    if p.networks
        .iter()
        .filter(|n| n.synced)
        .any(|n| !coins::consistent(n, balances.get(&n.network)))
    {
        return Err(CHANGED.into());
    }
    Ok(balances)
}

impl Tab {
    fn read(
        &self,
        client: &Client,
        scope: PortfolioScope,
        network: &Network,
    ) -> Result<Page, Problem> {
        if let Tab::Addresses = self {
            return addresses::read(client, scope, network);
        }
        if let Tab::Coins(filter) = self {
            let coins = client.coins(scope, &network.network)?;
            if !coins::complete(network, &coins) {
                return Err(CHANGED.into());
            }
            let locks = TagLocks::for_addresses(client, coins.iter().map(|c| &c.address_tags));
            return Ok(Page::Coins(network.clone(), coins.into(), *filter, locks));
        }
        let rows = client.transactions(scope, &network.network)?;
        let target = match self {
            Tab::Related(filter) => Some(Target::Filter(filter.clone())),
            Tab::Pending(hash) => Some(Target::Inspect(Selection {
                position: pending_position(&rows, hash)
                    .ok_or("The payment is no longer pending. Refresh the coin list.")?,
                untagged: false,
            })),
            Tab::Inspect(link) => Some(Target::Inspect(
                link.resolve(&rows)
                    .ok_or("This transaction is no longer in the list. Refresh the overview.")?,
            )),
            _ => None,
        };
        let locks =
            TagLocks::for_addresses(client, rows.iter().flat_map(|tx| tx.address_tags.values()));
        Ok(Page::Transactions(
            network.clone(),
            rows.into(),
            target,
            locks,
        ))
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
mod tests;
