//! A single read can be in flight. Publish the entire result together so a
//! failure half way through never mixes new balances with the previous ledger.

use crate::format::Unit;
use hw_client::{Client, Error, Network, Overview, Portfolio, Transaction};
use std::rc::Rc;

#[derive(Default)]
pub struct State {
    pub snapshot: Option<Snapshot>,
    pub unit: Option<Unit>,
    pub busy: bool,
    pub error: Option<String>,
}

pub struct Snapshot {
    pub overview: Overview,
    pub ledger: Option<Ledger>,
}

pub struct Ledger {
    pub holdings: Network,
    pub rows: Rc<[Transaction]>,
}

pub enum Message {
    Refresh,
    Open(String),
    Overview,
    Unit(Unit),
    Loaded(Result<Read, String>),
}

pub enum Effect {
    None,
    Render,
    Load(Request),
}

pub struct Request(Option<Scope>);

struct Scope {
    wallet: u64,
    portfolio: u64,
    network: String,
}

pub struct Read {
    overview: Overview,
    ledger: Option<(Network, Vec<Transaction>)>,
}

impl State {
    pub fn active(&self) -> Option<&Portfolio> {
        self.snapshot
            .as_ref()?
            .overview
            .portfolios
            .iter()
            .find(|p| p.active)
    }

    pub fn network(&self) -> Option<&str> {
        Some(&self.snapshot.as_ref()?.ledger.as_ref()?.holdings.network)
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
                    Ok(read) => {
                        self.error = None;
                        self.snapshot = Some(Snapshot {
                            overview: read.overview,
                            ledger: read.ledger.map(|(holdings, rows)| Ledger {
                                holdings,
                                rows: rows.into(),
                            }),
                        });
                    }
                    Err(error) => {
                        self.error = Some(error);
                        if self.snapshot.is_some() {
                            return Effect::None;
                        }
                    }
                }
            }
            _ if self.busy => return Effect::None,
            Message::Overview => {
                if let Some(snapshot) = &mut self.snapshot {
                    snapshot.ledger = None;
                }
            }
            Message::Unit(unit) => {
                if self.display_unit() == unit {
                    return Effect::None;
                }
                self.unit = Some(unit);
            }
            Message::Open(network) => return self.start(Some(network)),
            Message::Refresh => return self.start(self.network().map(str::to_owned)),
        }
        Effect::Render
    }

    fn start(&mut self, network: Option<String>) -> Effect {
        let scope = self.active().zip(network).map(|(p, network)| Scope {
            wallet: p.wallet,
            portfolio: p.portfolio,
            network,
        });
        self.busy = true;
        Effect::Load(Request(scope))
    }
}

impl Request {
    pub fn run(self, client: &Client) -> Result<Read, Error> {
        let overview = client.overview()?;
        // A terminal may have switched portfolios or hidden a network since
        // the last refresh. In either case return to the new overview.
        let ledger = if let Some(scope) = self.0
            && let Some(network) = scope.resolve(&overview)
        {
            let rows = client.transactions(scope.wallet, scope.portfolio, &scope.network)?;
            Some((network.clone(), rows))
        } else {
            None
        };
        Ok(Read { overview, ledger })
    }
}

impl Scope {
    fn resolve<'a>(&self, overview: &'a Overview) -> Option<&'a Network> {
        overview
            .portfolios
            .iter()
            .find(|p| p.active && p.wallet == self.wallet && p.portfolio == self.portfolio)?
            .networks
            .iter()
            .find(|n| n.network == self.network && n.synced)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_failed_refresh_keeps_the_last_successful_view() {
        let mut state = State::default();
        state.update(Message::Refresh);
        state.update(Message::Loaded(Ok(Read {
            overview: Overview {
                unit: "bit".into(),
                portfolios: vec![],
            },
            ledger: None,
        })));
        state.update(Message::Refresh);
        assert!(matches!(state.update(Message::Refresh), Effect::None));
        let effect = state.update(Message::Loaded(Err("Read failed".into())));
        assert!(matches!(effect, Effect::None));
        assert_eq!(state.error.as_deref(), Some("Read failed"));
        assert!(!state.busy);
        assert_eq!(state.display_unit(), Unit::Bit);
        assert!(state.snapshot.unwrap().overview.portfolios.is_empty());
    }
}
