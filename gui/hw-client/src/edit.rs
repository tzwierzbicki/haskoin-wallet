//! One explicit edit per process. The caller refreshes the affected views,
//! including after an uncertain reply. No command here is retried.

use crate::{
    Client, Error, OutPoint, PortfolioScope, Tag,
    addresses::plain_address,
    valid_hash, valid_network,
    wire::{HeldTransaction, Reply},
};

/// A wallet record from a scoped listing. Keep contacts out of this type
/// so a wallet that acquires a contact address cannot receive its edits.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum Record {
    Address {
        network: String,
        address: String,
    },
    /// Full transaction ID or the unsigned hash of a pending payment.
    Transaction {
        network: String,
        id: String,
    },
}

/// A single user decision. A deletion requires the caller's confirmation.
/// Contacts and settings of tags apply to the whole database.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum Edit {
    Label {
        record: Record,
        label: String,
    },
    Tag {
        record: Record,
        tag: String,
        add: bool,
    },
    CoinLock {
        network: String,
        outpoint: OutPoint,
        locked: bool,
    },
    NewContact {
        network: String,
        address: String,
        label: String,
        tag: Option<String>,
    },
    /// Only the address book entry on this network, even for a held address.
    ContactLabel {
        network: String,
        address: String,
        label: String,
    },
    DeleteContact {
        network: String,
        address: String,
    },
    TagLock {
        tag: String,
        locked: bool,
    },
    RenameTag {
        tag: String,
        name: String,
    },
    DeleteTag {
        tag: String,
    },
    /// Also creates an unused tag. None removes its colour.
    TagColor {
        tag: String,
        color: Option<String>,
    },
}

impl Error {
    /// A rejected edit can be corrected. Otherwise the write may have
    /// committed, and the caller must check the wallet before another edit.
    pub fn edit_refused(&self) -> bool {
        matches!(
            self,
            Self::Command { .. }
                | Self::InvalidNetwork
                | Self::InvalidEdit
                | Self::InvalidTag
                | Self::InvalidLabel
        )
    }
}

/// Check a tag before offering to save it. Invalid arguments would make
/// the parser exit without JSON, just like a lost reply to a write.
pub fn check_tag(tag: &str) -> Result<(), Error> {
    if tag.len() <= 32
        && tag
            .as_bytes()
            .first()
            .is_some_and(u8::is_ascii_alphanumeric)
        && tag
            .bytes()
            .all(|c| c.is_ascii_alphanumeric() || matches!(c, b'-' | b'_'))
    {
        Ok(())
    } else {
        Err(Error::InvalidTag)
    }
}

fn on_network(network: &str) -> Result<String, Error> {
    if !valid_network(network) {
        return Err(Error::InvalidNetwork);
    }
    Ok(format!("--network={network}"))
}

impl Client {
    /// Submit once and check the identity and outcome in the reply. Display
    /// any returned notice as plain text. It may identify pending payments.
    /// A scoped edit never falls back to the terminal selection.
    pub fn edit(&self, scope: Option<PortfolioScope>, edit: &Edit) -> Result<String, Error> {
        use Edit::*;
        let scoped = || {
            scope
                .map(|s| Vec::from(s.arguments()))
                .ok_or(Error::InvalidEdit)
        };
        let mut options = Vec::new();
        let coin;
        let (command, words): (_, Vec<&str>) = match edit {
            Label { record, label } => {
                options = scoped()?;
                ("label", vec![record.target(&mut options)?, label])
            }
            Tag { record, tag, add } => {
                check_tag(tag)?;
                options = scoped()?;
                let target = record.target(&mut options)?;
                (if *add { "tag" } else { "untag" }, vec![target, tag])
            }
            CoinLock {
                network,
                outpoint,
                locked,
            } => {
                if !valid_hash(&outpoint.txid) {
                    return Err(Error::InvalidEdit);
                }
                options = scoped()?;
                options.push(on_network(network)?);
                coin = format!("{}:{}", outpoint.txid, outpoint.index);
                (if *locked { "lockcoin" } else { "unlockcoin" }, vec![&coin])
            }
            NewContact {
                network,
                address,
                label,
                tag,
            } => {
                if label != label.trim() || label.chars().any(char::is_control) {
                    return Err(Error::InvalidLabel);
                }
                options.push(on_network(network)?);
                if let Some(tag) = tag {
                    check_tag(tag)?;
                    options.push(format!("--tag={tag}"));
                }
                ("newcontact", vec![address, label])
            }
            ContactLabel {
                network,
                address,
                label,
            } => {
                if !plain_address(network, address) {
                    return Err(Error::InvalidEdit);
                }
                options.push("--contact".into());
                options.push(on_network(network)?);
                ("label", vec![address, label])
            }
            DeleteContact { network, address } => {
                if !plain_address(network, address) {
                    return Err(Error::InvalidEdit);
                }
                options.push(on_network(network)?);
                options.push("--yes".into());
                ("deletecontact", vec![address])
            }
            _ => edit.tag_command(&mut options)?,
        };
        let (reply, stderr) = self.run_json(command, options, &words)?;
        if !edit.confirmed(command, scope, reply) {
            return Err(Error::InvalidResponse { command });
        }
        // Preserve line breaks in notices but keep NUL and terminal controls out of GTK.
        Ok(String::from_utf8_lossy(&stderr)
            .trim()
            .replace(|c: char| c.is_control() && !matches!(c, '\n' | '\t'), "�"))
    }
}

impl Record {
    fn target<'a>(&'a self, options: &mut Vec<String>) -> Result<&'a str, Error> {
        match self {
            Self::Address { network, address } if plain_address(network, address) => {
                options.push(on_network(network)?);
                Ok(address)
            }
            // hw refuses --network here. The label and tags follow the
            // transaction in every portfolio that holds it.
            Self::Transaction { network, id } if valid_hash(id) && valid_network(network) => Ok(id),
            _ => Err(Error::InvalidEdit),
        }
    }
}

impl Edit {
    // Only commands that change the tag itself. None take a portfolio.
    fn tag_command<'a>(
        &'a self,
        options: &mut Vec<String>,
    ) -> Result<(&'static str, Vec<&'a str>), Error> {
        let (command, words): (_, Vec<&str>) = match self {
            Self::TagLock { tag, locked } => {
                let flag = if *locked {
                    "--lock-coins"
                } else {
                    "--unlock-coins"
                };
                options.push(flag.into());
                ("tag", vec![tag])
            }
            Self::TagColor { tag, color } => {
                options.push(format!("--color={}", color.as_deref().unwrap_or("none")));
                ("tag", vec![tag])
            }
            Self::RenameTag { tag, name } => ("renametag", vec![tag, name]),
            Self::DeleteTag { tag } => {
                options.push("--yes".into());
                ("deletetag", vec![tag])
            }
            _ => return Err(Error::InvalidEdit),
        };
        for tag in &words {
            check_tag(tag)?;
        }
        Ok((command, words))
    }

    fn confirmed(&self, command: &str, scope: Option<PortfolioScope>, reply: Reply) -> bool {
        use Edit::*;
        let requested = scope.map(PortfolioScope::reference);
        match (self, reply) {
            (Label { record, .. } | Tag { record, .. }, Reply::Address { account, address }) => {
                matches!(record, Record::Address { network, address: expected }
                    if Some(account.portfolio) == requested && account.network == *network
                        && address.row.address == *expected
                        && address.row.account_type == account.account_type
                        && self.matches_fields(&address.row.label, &address.row.tags))
            }
            (Label { record, .. } | Tag { record, .. }, Reply::LabelledTxs { edit, txs }) => {
                edit == command
                    && scope.is_some_and(|scope| self.confirmed_transaction(scope, record, &txs))
            }
            (
                CoinLock {
                    network,
                    outpoint,
                    locked,
                },
                Reply::Coin { account, coin },
            ) => {
                Some(account.portfolio) == requested
                    && account.network == *network
                    && coin.outpoint == *outpoint
                    && coin.is_consistent()
                    && (coin.lock == Some(crate::CoinLock::User)) == *locked
            }
            (
                NewContact {
                    network,
                    address,
                    label,
                    tag,
                },
                Reply::Contact {
                    network: actual,
                    contact,
                },
            ) => {
                network == &actual
                    && contact_address(network, address, &contact.address)
                    && contact.label == *label
                    && match (tag, contact.tags.as_slice()) {
                        (None, []) => true,
                        (Some(name), [item]) => item.name.eq_ignore_ascii_case(name),
                        _ => false,
                    }
            }
            (
                ContactLabel {
                    network,
                    address,
                    label,
                },
                Reply::Contact {
                    network: actual,
                    contact,
                },
            ) => network == &actual && contact.address == *address && contact.label == *label,
            (
                DeleteContact { network, address },
                Reply::ContactDeleted {
                    network: actual,
                    contact,
                },
            ) => network == &actual && contact.address == *address,
            (TagLock { tag, locked }, Reply::Tags { tags }) => {
                matches!(tags.as_slice(), [item] if item.name.eq_ignore_ascii_case(tag) && item.locks_coins == *locked)
            }
            (TagColor { tag, color }, Reply::Tags { tags }) => {
                matches!(tags.as_slice(), [item] if item.name.eq_ignore_ascii_case(tag)
                    && item.color.as_deref().unwrap_or("none").eq_ignore_ascii_case(color.as_deref().unwrap_or("none")))
            }
            (RenameTag { tag, name }, Reply::TagRenamed { from, tag: item }) => {
                from.eq_ignore_ascii_case(tag) && item.name.eq_ignore_ascii_case(name)
            }
            (DeleteTag { tag }, Reply::TagDeleted { tag: item }) => {
                item.name.eq_ignore_ascii_case(tag)
            }
            _ => false,
        }
    }

    // The same ID can occur on several networks in the named portfolio.
    // hw edits each occurrence and returns one view per shown network.
    fn confirmed_transaction(
        &self,
        scope: PortfolioScope,
        record: &Record,
        views: &[HeldTransaction],
    ) -> bool {
        let Record::Transaction { network, id } = record else {
            return false;
        };
        let mut networks = std::collections::HashSet::new();
        for held in views {
            let tx = &held.tx.tx;
            if held.portfolio != scope.reference()
                || !valid_network(&held.network)
                || !networks.insert(&held.network)
                || held.tx.network != held.network
                || !(tx.txid.as_ref() == Some(id)
                    || tx.pending.as_ref().is_some_and(|p| p.nosighash == *id))
                || !self.matches_fields(&tx.label, &tx.tags)
            {
                return false;
            }
        }
        networks.contains(network)
    }

    fn matches_fields(&self, text: &str, tags: &[Tag]) -> bool {
        match self {
            Self::Label { label, .. } => label == text,
            Self::Tag { tag, add, .. } => {
                tags.iter().any(|item| item.name.eq_ignore_ascii_case(tag)) == *add
            }
            _ => false,
        }
    }
}

// hw accepts CashAddr without its prefix and upper-case Bech32. Keep
// Base58 case-sensitive. Address parsing and checksums belong to hw.
fn contact_address(network: &str, typed: &str, shown: &str) -> bool {
    if !plain_address(network, shown) {
        return false;
    }
    if let Some((_, payload)) = shown.split_once(':') {
        return shown.eq_ignore_ascii_case(typed) || payload.eq_ignore_ascii_case(typed);
    }
    shown == typed
        || (["bc1", "tb1", "bcrt1"]
            .iter()
            .any(|prefix| shown.starts_with(prefix))
            && shown.eq_ignore_ascii_case(typed))
}
