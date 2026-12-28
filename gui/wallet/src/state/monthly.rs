//! One optional read per overview. A redraw reuses this snapshot's result.
//! A new snapshot drops the only strong reference, even on the same portfolio.

use hw_client::{Client, Portfolio, Summary};
use std::{cell::OnceCell, collections::BTreeMap, rc::Rc};

pub type Figures = Result<BTreeMap<String, Summary>, String>;
pub type Cache = Rc<OnceCell<Figures>>;

pub struct Request {
    wallet: u64,
    portfolio: u64,
    networks: Vec<String>,
}

impl Request {
    pub fn new(active: &Portfolio) -> Option<Self> {
        let networks: Vec<_> = active
            .networks
            .iter()
            .filter(|n| n.synced)
            .map(|n| n.network.clone())
            .collect();
        (!networks.is_empty()).then_some(Self {
            wallet: active.wallet,
            portfolio: active.portfolio,
            networks,
        })
    }

    pub fn run(self, client: &Client) -> Figures {
        let networks: Vec<_> = self.networks.iter().map(String::as_str).collect();
        client
            .monthly(self.wallet, self.portfolio, &networks)
            .map_err(|error| super::Problem::from(error).detail())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        format::Unit,
        state::{Effect, Message, Page, Snapshot, State, activity::Activity},
        test_support::directory_portfolio,
    };
    use hw_client::Overview;

    #[test]
    fn a_unit_change_keeps_the_pending_chart_but_refresh_discards_it() {
        let mut state = State::default();
        for _ in 0..2 {
            let previous = Rc::downgrade(&state.monthly);
            let snapshot = Snapshot {
                overview: Overview {
                    offline_networks: Default::default(),
                    unit: "btc".into(),
                    portfolios: vec![directory_portfolio()],
                },
                page: Page::Overview(BTreeMap::new(), Ok(Activity::default())),
            };
            assert!(matches!(state.update(Message::Refresh), Effect::Load(_)));
            assert!(matches!(
                state.update(Message::Loaded(Ok(snapshot))),
                Effect::Render(Some(_))
            ));
            assert!(previous.upgrade().is_none());
            assert!(!state.reading());
        }
        let pending = Rc::downgrade(&state.monthly);
        assert!(matches!(
            state.update(Message::Unit(Unit::Sat)),
            Effect::Render(None)
        ));
        assert!(pending.upgrade().is_some());
    }

    #[test]
    fn no_network_has_monthly_figures_before_its_first_sync() {
        let mut portfolio = directory_portfolio();
        for network in &mut portfolio.networks {
            network.synced = false;
            network.last_sync = None;
        }
        assert!(Request::new(&portfolio).is_none());
    }
}
