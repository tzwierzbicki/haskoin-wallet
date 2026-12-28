//! A small preview of each visible ledger. A link identifies a payment
//! across reads, even when a new row has taken its place in the list.

use gtk::glib;
use hw_client::{Client, Error, Portfolio, Transaction};
use std::collections::{BTreeMap, VecDeque};

const LIMIT: usize = 6;

#[derive(Default)]
pub struct Activity {
    pub recent: Vec<Entry>,
    pub pending: Vec<Entry>,
    // Empty until hw exposes statement figures. The recent rows cover
    // only the head of each ledger and cannot supply monthly totals.
    pub monthly: BTreeMap<String, super::monthly::Summary>,
}

pub struct Entry {
    pub network: String,
    pub tx: Transaction,
}

impl Activity {
    pub fn read(client: &Client, portfolio: &Portfolio) -> Result<Self, Error> {
        let networks: Vec<_> = portfolio
            .networks
            .iter()
            .filter(|n| n.synced)
            .map(|n| n.network.as_str())
            .collect();
        client
            .activity(portfolio.wallet, portfolio.portfolio, &networks, LIMIT)
            .map(Self::from_rows)
    }

    fn from_rows(rows: Vec<(String, Transaction)>) -> Self {
        let mut activity = Self::default();
        let mut histories: Vec<VecDeque<Entry>> = Vec::new();
        for (network, tx) in rows {
            let entry = Entry { network, tx };
            if entry.tx.pending.is_some() {
                activity.pending.push(entry);
            } else if !entry.tx.dead {
                if let Some(history) = histories.iter_mut().find(|h| h[0].network == entry.network)
                {
                    history.push_back(entry);
                } else {
                    histories.push(VecDeque::from([entry]));
                }
            }
        }
        // Keep hw's order within each chain. Only compare the next available
        // rows across chains. hw writes fixed-width UTC timestamps. Pick
        // the first network in portfolio order when two times are equal.
        while activity.recent.len() < LIMIT {
            let Some(queue) = histories
                .iter_mut()
                .filter(|q| !q.is_empty())
                .min_by(|a, b| b[0].tx.time.cmp(&a[0].tx.time))
            else {
                break;
            };
            activity.recent.push(queue.pop_front().unwrap());
        }
        activity
    }
}

/// A transaction or a contact can categorize a payment. Tags on the
/// portfolio's addresses group coins and do not affect hw txs --untagged.
pub fn tags(tx: &Transaction) -> impl Iterator<Item = &str> {
    tx.tags
        .iter()
        .chain(tx.contacts.values().flat_map(|c| &c.tags))
        .map(|tag| tag.name.as_str())
}

// GTK exports window actions over D-Bus. GVariant's optional strings
// aren't valid D-Bus types, so an empty string denotes an absent ID.
#[derive(glib::Variant)]
pub struct Link {
    pub network: String,
    draft: String,
    txid: String,
    untagged: bool,
}

pub struct Selection {
    pub position: u32,
    pub untagged: bool,
}

impl Entry {
    pub fn link(&self, untagged: bool) -> Link {
        Link {
            network: self.network.clone(),
            draft: self
                .tx
                .pending
                .as_ref()
                .map(|p| p.nosighash.clone())
                .unwrap_or_default(),
            txid: self.tx.txid.clone().unwrap_or_default(),
            untagged,
        }
    }
}

impl Link {
    pub fn resolve(&self, rows: &[Transaction]) -> Option<Selection> {
        let draft = (!self.draft.is_empty()).then_some(self.draft.as_str());
        let txid = (!self.txid.is_empty()).then_some(self.txid.as_str());
        let position = rows
            .iter()
            .filter(|tx| !self.untagged || tags(tx).next().is_none())
            .position(|tx| matches_payment(tx, draft, txid))?;
        Some(Selection {
            position: position.try_into().ok()?,
            untagged: self.untagged,
        })
    }
}

// A draft retains its unsigned hash when signed. In history only the
// signed ID survives. A posted selection must never open a pending row.
pub fn matches_payment(tx: &Transaction, draft: Option<&str>, txid: Option<&str>) -> bool {
    match &tx.pending {
        Some(p) => draft == Some(p.nosighash.as_str()),
        None => txid.is_some() && txid == tx.txid.as_deref(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_support::support::ledger_rows;
    use glib::variant::StaticVariantType;

    #[test]
    fn the_overview_action_can_be_exported_on_dbus() {
        let signature = Link::static_variant_type();
        assert!(
            glib::Variant::is_signature(signature.as_str()),
            "{signature}"
        );
    }

    #[test]
    fn pending_payments_appear_once_and_replaced_rows_stay_out_of_recent_activity() {
        let activity = Activity::from_rows(
            ledger_rows()
                .into_iter()
                .map(|tx| ("btc".into(), tx))
                .collect(),
        );
        assert_eq!(activity.pending.len(), 1);
        assert_eq!(activity.pending[0].tx.label, "Draft replacement");
        let labels: Vec<_> = activity
            .recent
            .iter()
            .map(|row| row.tx.label.as_str())
            .collect();
        assert_eq!(labels, ["Workshop payment", "Funding"]);
    }

    #[test]
    fn the_newest_six_across_networks_keep_each_ledgers_order_even_with_missing_dates() {
        let rows = ledger_rows();
        let mut newer = rows[3].clone();
        newer.time = Some("2023-12-01T10:00:00Z".into());
        let mut unknown = rows[1].clone();
        unknown.time = None;
        let activity = Activity::from_rows(vec![
            ("btc".into(), rows[1].clone()),
            ("btc".into(), rows[3].clone()),
            ("bch".into(), newer),
            ("bch".into(), unknown),
            ("btcreg".into(), rows[1].clone()),
            ("btcreg".into(), rows[3].clone()),
            ("btctest4".into(), rows[3].clone()),
        ]);
        let items: Vec<_> = activity
            .recent
            .iter()
            .map(|row| (row.network.as_str(), row.tx.label.as_str()))
            .collect();
        assert_eq!(
            items,
            [
                ("bch", "Funding"),
                ("btc", "Workshop payment"),
                ("btc", "Funding"),
                ("btcreg", "Workshop payment"),
                ("btcreg", "Funding"),
                ("btctest4", "Funding")
            ]
        );
    }

    #[test]
    fn a_pending_link_follows_a_sent_payment_into_history() {
        let rows = ledger_rows();
        let mut tx = rows[1].clone();
        tx.pending = rows[0].pending.clone();
        let pending = tx.pending.as_mut().unwrap();
        pending.signed = true;
        pending.online = true;
        pending.conflicted = false;
        let entry = Entry {
            network: "btc".into(),
            tx,
        };
        let posted = &rows[1..];
        assert_eq!(entry.link(false).resolve(posted).unwrap().position, 0);
    }

    #[test]
    fn a_removed_draft_cannot_open_an_unrelated_payment_at_the_same_position() {
        let rows = ledger_rows();
        let draft = Entry {
            network: "btc".into(),
            tx: rows[0].clone(),
        };
        assert!(draft.link(false).resolve(&rows[1..]).is_none());
    }

    #[test]
    fn a_link_to_an_untagged_receipt_expires_when_it_gets_a_tag() {
        let mut rows = ledger_rows();
        let entry = Entry {
            network: "btc".into(),
            tx: rows[3].clone(),
        };
        rows[3].tags = rows[1].tags.clone();
        assert!(entry.link(true).resolve(&rows).is_none());
    }
}
