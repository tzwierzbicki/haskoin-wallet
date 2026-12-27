//! Reconcile wallet responses before offering a breakdown of the portfolio.
//! A confirmation count alone says nothing about a coin's availability.

use hw_client::{Coin, CoinBalance, CoinLock, Network};

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Filter {
    All,
    Spendable,
    Unspendable,
    Pending,
    User,
    Tag,
    Tokens,
    Waiting,
}

impl Filter {
    pub const OPTIONS: [(Self, &'static str, &'static str); 8] = [
        (Self::All, "all", "All coins"),
        (Self::Spendable, "spendable", "Spendable"),
        (Self::Unspendable, "unspendable", "Unspendable"),
        (Self::Pending, "pending", "Pending payments"),
        (Self::User, "user", "Locked by you"),
        (Self::Tag, "tag", "Locked by tag"),
        (Self::Tokens, "tokens", "Locked by tokens"),
        (Self::Waiting, "waiting", "Not spendable yet"),
    ];

    pub fn from_name(name: &str) -> Option<Self> {
        Self::OPTIONS
            .iter()
            .find(|(_, key, _)| *key == name)
            .map(|item| item.0)
    }

    pub fn matches(self, coin: &Coin) -> bool {
        match self {
            Self::All => true,
            Self::Spendable => coin.spendable,
            Self::Unspendable => !coin.spendable,
            Self::Pending => matches!(
                coin.lock,
                Some(CoinLock::Transaction | CoinLock::Replacement)
            ),
            Self::User => coin.lock == Some(CoinLock::User),
            Self::Tag => coin.lock == Some(CoinLock::Tag),
            Self::Tokens => coin.lock == Some(CoinLock::Tokens),
            Self::Waiting => coin.lock.is_none() && !coin.spendable,
        }
    }
}

/// A synced network with no coins can be absent from the balances listing.
pub(super) fn consistent(network: &Network, balance: Option<&CoinBalance>) -> bool {
    let b = &network.balance;
    match balance {
        None => b.coins == 0 && b.total == 0 && b.spendable == 0,
        Some(detail) => detail.total == b.total && detail.spendable == b.spendable,
    }
}

pub(super) fn complete(network: &Network, coins: &[Coin]) -> bool {
    let sum = |filter: Filter| {
        coins
            .iter()
            .filter(|c| filter.matches(c))
            .map(|c| c.value)
            .try_fold(0_u64, u64::checked_add)
    };
    coins.len() as u64 == network.balance.coins
        && sum(Filter::All) == Some(network.balance.total)
        && sum(Filter::Spendable) == Some(network.balance.spendable)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_support::{funded_network, support};

    #[test]
    fn a_missing_balance_breakdown_cannot_hide_a_held_coin() {
        assert!(!consistent(&funded_network(), None));
    }

    #[test]
    fn a_coin_list_with_the_right_total_but_a_different_spendable_amount_is_rejected() {
        let mut coins = support::coin_rows();
        coins[1].lock = None;
        coins[1].spendable = true;
        // The extra 2,000 sat brings spendable to 9,000 instead of 7,000.
        assert!(!complete(&funded_network(), &coins));
    }

    #[test]
    fn a_user_lock_keeps_an_unconfirmed_coin_out_of_the_waiting_list() {
        let mut coins = support::coin_rows();
        let coin = &mut coins[0];
        coin.spendable = false;
        assert!(Filter::Waiting.matches(coin));
        coin.lock = Some(CoinLock::User);
        assert!(Filter::User.matches(coin));
        assert!(!Filter::Waiting.matches(coin));
    }

    #[test]
    fn pending_replacements_and_pending_spends_share_the_same_balance_category() {
        let mut coins = support::coin_rows();
        let coin = &mut coins[2];
        coin.lock = Some(CoinLock::Replacement);
        assert!(Filter::Pending.matches(coin));
    }
}
