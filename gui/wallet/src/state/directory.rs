//! A directory belongs to the database, even without an active portfolio.
//! Only the jump to a ledger needs a portfolio and a network.

use super::{Client, Page, Problem};

#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Directory {
    Contacts,
    Tags,
}

impl Directory {
    pub(super) fn read(self, client: &Client) -> Result<Page, Problem> {
        match self {
            Self::Contacts => client.contacts().map(|rows| Page::Contacts(rows.into())),
            Self::Tags => client.tags().map(|rows| Page::Tags(rows.into())),
        }
        .map_err(Problem::from)
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Match {
    Contact(String),
    Tag(String, Option<String>),
}

/// Follow a tag to the record that owns it. The same address can be a
/// contact and a wallet address, or a contact on more than one network.
#[derive(Clone)]
pub enum Source {
    Contact(String),
    Address(String),
}

impl Source {
    pub(super) fn position(&self, network: &str, page: &Page) -> Result<Option<u32>, Problem> {
        let index = match (self, page) {
            (Self::Contact(address), Page::Contacts(rows)) => rows
                .iter()
                .position(|c| c.network == network && c.address == *address)
                .ok_or("This contact is no longer in the address book. Refresh the wallet.")?,
            (Self::Address(address), Page::Addresses(_, rows, _)) => rows
                .iter()
                .position(|a| a.address == *address)
                .ok_or("This address is no longer in this portfolio. Refresh the wallet.")?,
            // The network or portfolio disappeared. Keep the normal overview fallback.
            _ => return Ok(None),
        };
        Ok(Some(
            u32::try_from(index).map_err(|_| "Too many records to open this row.")?,
        ))
    }
}
