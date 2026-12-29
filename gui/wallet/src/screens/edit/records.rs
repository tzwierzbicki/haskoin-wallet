//! Labels and tags refer to the record itself. A transaction may also
//! show tags from an address or contact, which belong to another record.

use super::Form;
use crate::format::{Unit, amount, network_name, unit_name};
use crate::screens::ledger::tag;
use adw::prelude::*;
use hw_client::{Address, Coin, CoinLock, Edit, Portfolio, Record, Tag, Transaction};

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

    pub fn address(
        action: &str,
        portfolio: &Portfolio,
        network: &str,
        row: &Address,
    ) -> Option<Self> {
        if row.internal && action == "label" {
            return None;
        }
        let record = Record::Address {
            network: network.into(),
            address: row.address.clone(),
        };
        let form = Self::record(action, record, &row.label, &row.tags)?;
        Some(form.in_portfolio(portfolio, network))
    }

    pub fn transaction(
        action: &str,
        portfolio: &Portfolio,
        network: &str,
        row: &Transaction,
    ) -> Option<Self> {
        let id = row
            .pending
            .as_ref()
            .map(|p| &p.nosighash)
            .or(row.txid.as_ref())?;
        let record = Record::Transaction {
            network: network.into(),
            id: id.clone(),
        };
        let form = Self::record(action, record, &row.label, &row.tags)?;
        Some(form.in_portfolio(portfolio, network))
    }

    fn record(action: &str, record: Record, label: &str, tags: &[Tag]) -> Option<Self> {
        let form = match action {
            "label" => {
                let entry = gtk::Entry::builder().text(label).build();
                let input = entry.clone();
                let form = Self::new("Edit label", "Save", {
                    let record = record.clone();
                    move || Edit::Label {
                        record,
                        label: input.text().into(),
                    }
                });
                form.field("Label", &entry);
                form.note("Leave the label empty to clear it.");
                form
            }
            "tag" => {
                let entry = gtk::Entry::new();
                let input = entry.clone();
                let mut form = Self::new("Add tag", "Add tag", {
                    let record = record.clone();
                    move || Edit::Tag {
                        record,
                        tag: input.text().into(),
                        add: true,
                    }
                });
                form.picker = Some(form.tag_field("Tag", &entry, tags));
                form.require_new_tag(&entry, tags);
                form.note("Use one word with letters a–z, digits, dashes or underscores.");
                form
            }
            "untag" if !tags.is_empty() => {
                let names: Vec<_> = tags.iter().map(|t| t.name.as_str()).collect();
                let choice = gtk::DropDown::from_strings(&names);
                choice.set_enable_search(tags.len() > 10);
                tag::decorate(
                    &choice,
                    tags.iter()
                        .map(|t| (t.name.clone(), t.color.clone()))
                        .collect::<std::collections::BTreeMap<_, _>>()
                        .into(),
                    32,
                );
                let selected = choice.clone();
                let form = Self::new("Remove tag", "Remove tag", {
                    let record = record.clone();
                    move || Edit::Tag {
                        record,
                        tag: super::selected(&selected),
                        add: false,
                    }
                });
                form.field("Tag to remove", &choice);
                form
            }
            _ => return None,
        };
        match record {
            Record::Transaction { id, .. } => {
                form.note("This changes the transaction in every portfolio and on every network that holds it.");
                form.identifier(&id);
            }
            Record::Address { address, .. } => {
                match action {
                    "tag" => form.note("A locking tag can prevent spending coins at this address, including in pending payments."),
                    "untag" => form.note("Removing a locking tag can make coins at this address spendable."),
                    _ => (),
                }
                form.identifier(&address);
            }
        }
        Some(form)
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
