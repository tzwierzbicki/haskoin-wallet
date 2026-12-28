//! A directory belongs to the database, even without an active portfolio.
//! Only the jump to a ledger needs a portfolio and a network.

use super::{Client, Page};

#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Directory {
    Contacts,
    Tags,
}

impl Directory {
    pub(super) fn read(self, client: &Client) -> Result<Page, String> {
        match self {
            Self::Contacts => client.contacts().map(|rows| Page::Contacts(rows.into())),
            Self::Tags => client.tags().map(|rows| Page::Tags(rows.into())),
        }
        .map_err(|e| e.to_string())
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Match {
    Contact(String),
    Tag(String),
}
