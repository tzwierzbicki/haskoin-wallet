//! Database-wide directories. Counts and contact ownership are independent
//! of the active portfolio, including when no portfolio exists.

use std::collections::HashSet;

use serde::Deserialize;

use crate::{
    Client, Contact, Error, Tag,
    addresses::plain_address,
    valid_network,
    wire::{Reply, nullable},
};

/// A contact with the network of its address book group.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct ContactEntry {
    pub network: String,
    pub address: String,
    pub label: String,
    pub created: String,
    pub tags: Vec<Tag>,
    /// The wallet address that also holds this contact's address, if any.
    pub own_address: Option<ContactHolder>,
}

/// Where a contact's address is held, on the contact's network.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct ContactHolder {
    pub wallet: u64,
    pub portfolio: u64,
    #[serde(rename = "type")]
    pub account_type: String,
    pub path: String,
}

/// A tag's database-wide counts, including records in other portfolios.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct TagUsage {
    pub name: String,
    #[serde(deserialize_with = "nullable")]
    pub color: Option<String>,
    #[serde(rename = "lockscoins")]
    pub locks_coins: bool,
    pub addresses: u64,
    pub contacts: u64,
    pub txs: u64,
}

#[derive(Deserialize)]
pub(crate) struct ContactGroup {
    network: String,
    contacts: Vec<ListedContact>,
}

#[derive(Deserialize)]
struct ListedContact {
    #[serde(flatten)]
    contact: Contact,
    #[serde(rename = "ownaddress")]
    own_address: Option<ContactHolder>,
}

fn valid_tag(name: &str, color: Option<&str>) -> bool {
    !name.is_empty() && color.is_none_or(|color| !color.is_empty())
}

impl ContactHolder {
    fn valid(&self) -> bool {
        let mut parts = self.path.split('/');
        !self.account_type.is_empty()
            && parts.next() == Some("")
            && matches!(parts.next(), Some("0" | "1"))
            && parts.next().is_some_and(|index| {
                index
                    .parse::<u32>()
                    .is_ok_and(|value| index == value.to_string())
            })
            && parts.next().is_none()
    }
}

impl Client {
    /// Read all contacts without requiring or changing the active portfolio.
    pub fn contacts(&self) -> Result<Vec<ContactEntry>, Error> {
        let invalid = Error::InvalidResponse {
            command: "contacts",
        };
        let Reply::Contacts { groups } = self.run("contacts", &[])? else {
            return Err(invalid);
        };
        let mut networks = HashSet::new();
        let mut entries = Vec::new();
        for group in groups {
            if !valid_network(&group.network) || !networks.insert(group.network.clone()) {
                return Err(invalid);
            }
            let mut addresses = HashSet::new();
            for ListedContact {
                contact,
                own_address,
            } in group.contacts
            {
                let mut tags = HashSet::new();
                if !plain_address(&group.network, &contact.address)
                    || !addresses.insert(contact.address.clone())
                    || contact.created.is_empty()
                    || !contact.tags.iter().all(|tag| {
                        valid_tag(&tag.name, tag.color.as_deref()) && tags.insert(&tag.name)
                    })
                    || own_address.as_ref().is_some_and(|holder| !holder.valid())
                {
                    return Err(invalid);
                }
                entries.push(ContactEntry {
                    network: group.network.clone(),
                    address: contact.address,
                    label: contact.label,
                    created: contact.created,
                    tags: contact.tags,
                    own_address,
                });
            }
        }
        Ok(entries)
    }

    /// Read tag settings and usage across the database, without a portfolio.
    pub fn tags(&self) -> Result<Vec<TagUsage>, Error> {
        let invalid = Error::InvalidResponse { command: "tags" };
        let Reply::Tags { tags } = self.run("tags", &[])? else {
            return Err(invalid);
        };
        let mut names = HashSet::new();
        if !tags
            .iter()
            .all(|tag| valid_tag(&tag.name, tag.color.as_deref()) && names.insert(&tag.name))
        {
            return Err(invalid);
        }
        Ok(tags)
    }
}
