//! The ledger needs the whole history of one network. The overview asks
//! for just the newest rows of each network, plus all pending payments.

use crate::{
    Client, Error, PortfolioRef, Transaction, valid_network,
    wire::{History, Reply},
};

type NetworkRows = Vec<(String, Transaction)>;

impl Client {
    /// Read up to `limit` posted transactions per visible, synced network,
    /// followed by all pending payments for those networks. Each listing
    /// keeps the order supplied by `hw`. An empty scope runs no commands.
    pub fn activity(
        &self,
        wallet: u64,
        portfolio: u64,
        networks: &[&str],
        limit: usize,
    ) -> Result<Vec<(String, Transaction)>, Error> {
        if networks.is_empty() {
            return Ok(Vec::new());
        }
        if networks.iter().any(|name| !valid_network(name)) {
            return Err(Error::InvalidNetwork);
        }

        let requested = PortfolioRef { wallet, portfolio };
        let (mut rows, pending) = self.listings(requested, networks, &[], || {
            let mut rows = Vec::new();
            for &network in networks {
                let history = self.history(requested, network, Some(limit))?;
                rows.extend(history.into_iter().map(|tx| (network.to_owned(), tx)));
            }
            Ok(rows)
        })?;
        rows.extend(pending);
        Ok(rows)
    }

    /// Read the requested active portfolio's pending rows followed by its
    /// transaction history, keeping the order and running balances from `hw`.
    pub fn transactions(
        &self,
        wallet: u64,
        portfolio: u64,
        network: &str,
    ) -> Result<Vec<Transaction>, Error> {
        if !valid_network(network) {
            return Err(Error::InvalidNetwork);
        }
        let requested = PortfolioRef { wallet, portfolio };
        let (history, pending) =
            self.listings(requested, &[network], &["--network", network], || {
                self.history(requested, network, None)
            })?;
        if pending.is_empty() {
            return Ok(history);
        }
        Ok(pending
            .into_iter()
            .map(|(_, tx)| tx)
            .chain(history)
            .collect())
    }

    // Each hw command reads its own snapshot. If sync moves a payment
    // between listings, combining them can lose the payment or show it
    // twice. Check the scoped pending rows on both sides of history.
    fn listings<T>(
        &self,
        requested: PortfolioRef,
        networks: &[&str],
        args: &[&str],
        history: impl FnOnce() -> Result<T, Error>,
    ) -> Result<(T, NetworkRows), Error> {
        self.require_active(requested)?;
        let pending = self.pending(requested, networks, args)?;
        let rows = history()?;
        let after = self.pending(requested, networks, args)?;
        self.require_active(requested)?;
        if pending != after {
            return Err(Error::PendingChanged);
        }
        Ok((rows, pending))
    }

    fn history(
        &self,
        requested: PortfolioRef,
        network: &str,
        limit: Option<usize>,
    ) -> Result<Vec<Transaction>, Error> {
        let History { kind, groups } = match limit {
            Some(max) => self.run("txs", &["--network", network, "--max", &max.to_string()])?,
            None => self.run("txs", &["--network", network])?,
        };
        let count = groups.iter().map(|g| g.txs.len()).sum();
        if kind != "txs" || limit.is_some_and(|max| count > max) {
            return Err(Error::InvalidResponse { command: "txs" });
        }
        let mut history = Vec::with_capacity(count);
        for group in groups {
            if group.portfolio != requested || group.network != network || !group.synced {
                return Err(Error::InvalidResponse { command: "txs" });
            }
            for mut row in group.txs {
                if row.network != network
                    || row.tx.pending.is_some()
                    || row.tx.txid.is_none()
                    || !row.tx.has_valid_outputs()
                {
                    return Err(Error::InvalidResponse { command: "txs" });
                }
                row.tx.balance = row.balance;
                history.push(row.tx);
            }
        }

        Ok(history)
    }

    // Even a single-network pendingtxs read includes other portfolios.
    fn pending(
        &self,
        requested: PortfolioRef,
        networks: &[&str],
        args: &[&str],
    ) -> Result<Vec<(String, Transaction)>, Error> {
        let Reply::PendingTxs { txs } = self.run("pendingtxs", args)? else {
            return Err(Error::InvalidResponse {
                command: "pendingtxs",
            });
        };
        let mut pending = Vec::new();
        for row in txs {
            if row.portfolio != requested || !networks.contains(&row.network.as_str()) {
                continue;
            }
            if row.tx.network != row.network
                || row.tx.tx.pending.is_none()
                || !row.tx.tx.has_valid_outputs()
            {
                return Err(Error::InvalidResponse {
                    command: "pendingtxs",
                });
            }
            pending.push((row.network, row.tx.tx));
        }
        Ok(pending)
    }
}
