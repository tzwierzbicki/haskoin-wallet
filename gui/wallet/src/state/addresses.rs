//! Publish both address chains together. A sync or another terminal can
//! change the wallet between the portfolio read and either listing.

use super::{Client, Network, Page, Problem, Scope};

impl Scope {
    pub(super) fn addresses(&self, client: &Client, network: &Network) -> Result<Page, Problem> {
        let read = |change| client.addresses(self.wallet, self.portfolio, &self.network, change);
        let mut rows = read(false)?;
        rows.extend(read(true)?);

        // Only these two amounts come from the same coins as the portfolio
        // totals. The store supplies the confirmation figures separately.
        let mut total = 0_u128;
        let mut spendable = 0_u128;
        for row in &rows {
            if row.balance.is_some() != network.synced {
                return Err(
                    "The network sync status changed. Refresh to read the addresses again.".into(),
                );
            }
            if let Some(balance) = &row.balance {
                total += u128::from(balance.total);
                spendable += u128::from(balance.spendable);
            }
        }
        if network.synced
            && (total != u128::from(network.balance.total)
                || spendable != u128::from(network.balance.spendable))
        {
            return Err(
                "The address balances and portfolio disagree. Refresh to read them again.".into(),
            );
        }
        Ok(Page::Addresses(network.clone(), rows.into()))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        state::Tab,
        test_support::{funded_network, support},
    };

    #[test]
    fn both_chains_together_account_for_the_portfolio_balance() {
        let fake = support::addresses(support::RECEIVING, support::CHANGE);
        let scope = Scope {
            wallet: 1,
            portfolio: 2,
            network: "btc".into(),
            tab: Tab::Addresses,
        };
        // 2,000 + 50,000 sat receiving and 7,000 sat change, only change spendable.
        let Page::Addresses(_, rows) = scope.read(&fake.client(), &funded_network()).unwrap()
        else {
            panic!("Expected an address listing");
        };
        assert_eq!(rows.len(), 5);
        assert!(rows[4].internal);
    }

    #[test]
    fn a_first_sync_between_receiving_and_change_reads_invalidates_the_page() {
        let fake = support::addresses(support::UNSYNCED_ADDRESSES, support::CHANGE);
        let scope = Scope {
            wallet: 1,
            portfolio: 2,
            network: "btc".into(),
            tab: Tab::Addresses,
        };
        let mut network = funded_network();
        network.synced = false;
        network.last_sync = None;
        assert_eq!(
            scope
                .read(&fake.client(), &network)
                .err()
                .map(|e| e.detail())
                .as_deref(),
            Some("The network sync status changed. Refresh to read the addresses again.")
        );
    }

    #[test]
    fn a_missing_change_balance_cannot_be_published_as_a_complete_listing() {
        let fake = support::addresses(support::RECEIVING, r#"{"type":"addresses","groups":[]}"#);
        let scope = Scope {
            wallet: 1,
            portfolio: 2,
            network: "btc".into(),
            tab: Tab::Addresses,
        };
        assert_eq!(
            scope
                .read(&fake.client(), &funded_network())
                .err()
                .map(|e| e.detail())
                .as_deref(),
            Some("The address balances and portfolio disagree. Refresh to read them again.")
        );
    }
}
