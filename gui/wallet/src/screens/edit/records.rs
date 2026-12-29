//! Coin locks require explicit confirmation for the selected outpoint.

use super::Form;
use crate::format::{Unit, amount, network_name, unit_name};
use adw::prelude::*;
use hw_client::{Coin, CoinLock, Edit, Portfolio};

impl Form {
    fn in_portfolio(mut self, portfolio: &Portfolio, network: &str) -> Self {
        self.scope = Some(portfolio.into());
        self.subtitle = format!(
            "wallet{}  ·  {}  ·  {}",
            portfolio.wallet,
            portfolio.name,
            network_name(network)
        );
        self
    }

    pub fn coin(
        action: &str,
        portfolio: &Portfolio,
        network: &str,
        coin: &Coin,
        unit: Unit,
    ) -> Option<Self> {
        let (locked, title, note) = match (action, coin.lock) {
            ("lock-coin", None | Some(CoinLock::Tag)) => (
                true,
                "Lock coin",
                "Keep this coin out of payments until you unlock it.",
            ),
            ("unlock-coin", Some(CoinLock::User)) => (
                false,
                "Unlock coin",
                "Remove your lock on this coin. Other restrictions can still prevent spending.",
            ),
            _ => return None,
        };
        let edit = Edit::CoinLock {
            network: network.into(),
            outpoint: coin.outpoint.clone(),
            locked,
        };
        let form = Self::new(title, title, move || edit).in_portfolio(portfolio, network);
        form.fields.append(&super::label(
            &format!("{} {}", amount(coin.value, unit), unit_name(network, unit)),
            "title-2",
        ));
        form.identifier(&format!("{}:{}", coin.outpoint.txid, coin.outpoint.index));
        form.identifier(&coin.address);
        form.note(note);
        Some(form)
    }
}
