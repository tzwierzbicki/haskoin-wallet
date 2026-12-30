//! Publish both address chains together. A sync or another terminal can
//! change the wallet between the portfolio read and either listing.

use super::{Address, Client, Network, Page, PortfolioScope, Problem};
use std::{collections::BTreeMap, sync::Arc};

/// The address listing only supplies tag names and colours. A missing
/// setting must never be interpreted as permission to remove a lock.
#[derive(Clone, Default)]
pub struct TagLocks(Arc<BTreeMap<String, bool>>);

impl TagLocks {
    pub(super) fn for_addresses<'a>(
        client: &Client,
        mut groups: impl Iterator<Item = &'a Vec<hw_client::Tag>>,
    ) -> Self {
        if !groups.any(|tags| !tags.is_empty()) {
            return Self::default();
        }
        Self::read(client)
    }

    pub fn read(client: &Client) -> Self {
        let mut locks = BTreeMap::new();
        for tag in client.tags().unwrap_or_default() {
            let locked = locks.entry(tag.name.to_ascii_lowercase()).or_default();
            *locked |= tag.locks_coins;
        }
        Self(Arc::new(locks))
    }

    pub fn is_locking(&self, name: &str) -> bool {
        self.get(name) == Some(true)
    }

    pub fn get(&self, name: &str) -> Option<bool> {
        self.0.get(&name.to_ascii_lowercase()).copied()
    }
}

// hw groups by account. Its fixed-width UTC timestamps sort directly,
// with the path breaking ties when a scan creates a batch in one second.
fn newest_first(rows: &mut [Address]) {
    rows.sort_unstable_by(|a, b| {
        b.created
            .cmp(&a.created)
            .then_with(|| a.account_type.cmp(&b.account_type))
            .then_with(|| b.index.cmp(&a.index))
    });
}

pub(super) fn read(
    client: &Client,
    scope: PortfolioScope,
    network: &Network,
) -> Result<Page, Problem> {
    let read = |change| -> Result<_, Problem> {
        let mut rows = client.addresses(scope, &network.network, change)?;
        newest_first(&mut rows);
        Ok(rows)
    };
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
    let locks = TagLocks::for_addresses(client, rows.iter().map(|row| &row.tags));
    Ok(Page::Addresses(network.clone(), rows.into(), locks))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_support::{directory_portfolio, funded_network, support};

    // A newly issued bip84 address should lead even when hw lists bip44 first.
    #[test]
    fn receiving_addresses_from_both_accounts_appear_in_creation_order_newest_first() {
        let receiving = support::RECEIVING.replace("2023-11-14T22:12:20Z", "2023-11-15T11:00:00Z");
        let fake = support::addresses(&receiving, support::CHANGE);
        let scope = PortfolioScope::from(&directory_portfolio());
        let Page::Addresses(_, rows, _) = read(&fake.client(), scope, &funded_network()).unwrap()
        else {
            panic!("Expected an address listing");
        };
        let labels: Vec<_> = rows
            .iter()
            .filter(|a| !a.internal)
            .map(|a| a.label.as_str())
            .collect();
        assert_eq!(
            labels,
            ["Invoice 17", "Reserve", "Invoice 16", "Workshop funds"]
        );
    }

    // Addresses issued in the same second should keep the highest index first per account.
    #[test]
    fn simultaneous_addresses_have_a_stable_order_by_path() {
        let mut rows = support::address_rows(false);
        rows.reverse();
        for a in &mut rows {
            a.created = "2023-11-16T08:18:00Z".into();
        }
        newest_first(&mut rows);
        let labels: Vec<_> = rows.iter().map(|a| a.label.as_str()).collect();
        assert_eq!(
            labels,
            ["Reserve", "Workshop funds", "Invoice 17", "Invoice 16"]
        );
    }

    #[test]
    fn both_chains_together_account_for_the_portfolio_balance() {
        let fake = support::addresses(support::RECEIVING, support::CHANGE);
        let scope = PortfolioScope::from(&directory_portfolio());
        // 2,000 + 50,000 sat receiving and 7,000 sat change, only change spendable.
        let Page::Addresses(_, rows, _) = read(&fake.client(), scope, &funded_network()).unwrap()
        else {
            panic!("Expected an address listing");
        };
        assert_eq!(rows.len(), 5);
        assert!(rows[4].internal);
    }

    #[test]
    fn a_first_sync_between_receiving_and_change_reads_invalidates_the_page() {
        let fake = support::addresses(support::UNSYNCED_ADDRESSES, support::CHANGE);
        let scope = PortfolioScope::from(&directory_portfolio());
        let mut network = funded_network();
        network.synced = false;
        network.last_sync = None;
        assert_eq!(
            read(&fake.client(), scope, &network)
                .err()
                .map(|e| e.detail())
                .as_deref(),
            Some("The network sync status changed. Refresh to read the addresses again.")
        );
    }

    #[test]
    fn a_missing_change_balance_cannot_be_published_as_a_complete_listing() {
        let fake = support::addresses(support::RECEIVING, r#"{"type":"addresses","groups":[]}"#);
        let scope = PortfolioScope::from(&directory_portfolio());
        assert_eq!(
            read(&fake.client(), scope, &funded_network())
                .err()
                .map(|e| e.detail())
                .as_deref(),
            Some("The address balances and portfolio disagree. Refresh to read them again.")
        );
    }
}
