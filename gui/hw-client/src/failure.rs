//! Failure details shared by command errors and networks left out of sync.

use std::fmt;

use serde::{Deserialize, Deserializer, de};

use crate::valid_network;

/// A reason reported by `hw` that a client can act on.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
#[non_exhaustive]
pub enum Reason {
    NotSetup,
    InvalidConfig,
    DatabaseBusy,
    DatabaseIncompatible,
    DatabaseDamaged,
    HiddenNetwork,
    NoServer,
    Cancelled,
    Declined,
    SyncFirst,
    UnknownPortfolio,
    NotInPortfolio,
    ServerDown,
    ServerNotReady,
    WrongNetwork,
    OtherChain,
}

impl Reason {
    fn of_server(self) -> bool {
        matches!(
            self,
            Self::ServerDown | Self::ServerNotReady | Self::WrongNetwork | Self::OtherChain
        )
    }
}

fn reason<'de, D: Deserializer<'de>>(decoder: D) -> Result<Option<Reason>, D::Error> {
    Ok(match String::deserialize(decoder)?.as_str() {
        "notsetup" => Some(Reason::NotSetup),
        "invalidconfig" => Some(Reason::InvalidConfig),
        "databasebusy" => Some(Reason::DatabaseBusy),
        "databaseincompatible" => Some(Reason::DatabaseIncompatible),
        "databasedamaged" => Some(Reason::DatabaseDamaged),
        "hiddennetwork" => Some(Reason::HiddenNetwork),
        "noserver" => Some(Reason::NoServer),
        "cancelled" => Some(Reason::Cancelled),
        "declined" => Some(Reason::Declined),
        "syncfirst" => Some(Reason::SyncFirst),
        "unknownportfolio" => Some(Reason::UnknownPortfolio),
        "notinportfolio" => Some(Reason::NotInPortfolio),
        "serverdown" => Some(Reason::ServerDown),
        "servernotready" => Some(Reason::ServerNotReady),
        "wrongnetwork" => Some(Reason::WrongNetwork),
        "otherchain" => Some(Reason::OtherChain),
        _ => None,
    })
}

#[derive(Deserialize)]
struct Details {
    #[serde(rename = "error", deserialize_with = "message")]
    message: String,
    #[serde(default, deserialize_with = "reason")]
    reason: Option<Reason>,
}

pub(crate) fn message<'de, D: Deserializer<'de>>(decoder: D) -> Result<String, D::Error> {
    let text = String::deserialize(decoder)?;
    if !valid_message(&text) {
        return Err(de::Error::custom("invalid failure message"));
    }
    Ok(text)
}

pub(crate) fn valid_message(text: &str) -> bool {
    !text.trim().is_empty()
        && !text
            .chars()
            .any(|c| c.is_control() && c != '\n' && c != '\t')
}

fn network<'de, D: Deserializer<'de>>(decoder: D) -> Result<String, D::Error> {
    let name = String::deserialize(decoder)?;
    if !valid_network(&name) {
        return Err(de::Error::custom("invalid failure network"));
    }
    Ok(name)
}

fn optional_network<'de, D: Deserializer<'de>>(decoder: D) -> Result<Option<String>, D::Error> {
    network(decoder).map(Some)
}

/// The details of an error response. Debug output omits the `hw` sentence.
pub struct CommandFailure {
    details: Details,
    network: Option<String>,
}

impl CommandFailure {
    pub(crate) fn decode(json: &[u8]) -> Option<Self> {
        #[derive(Deserialize)]
        #[serde(tag = "type", rename_all = "lowercase")]
        enum Reply {
            Error {
                #[serde(flatten)]
                details: Details,
                #[serde(default, deserialize_with = "optional_network")]
                network: Option<String>,
            },
        }

        let Reply::Error { details, network } = serde_json::from_slice(json).ok()?;
        if details.reason == Some(Reason::OtherChain)
            || details
                .reason
                .is_some_and(|reason| reason.of_server() != network.is_some())
        {
            return None;
        }
        Some(Self { details, network })
    }

    pub(crate) fn reason(&self) -> Option<Reason> {
        self.details.reason
    }

    pub(crate) fn message(&self) -> &str {
        &self.details.message
    }

    pub(crate) fn network(&self) -> Option<&str> {
        self.network.as_deref()
    }
}

impl fmt::Debug for CommandFailure {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("CommandFailure").finish_non_exhaustive()
    }
}

/// An entry in `notsynced` or `notsearched` in a sync or recovery response.
pub struct FailedNetwork {
    details: Details,
    network: String,
}

impl FailedNetwork {
    /// The reason when this client recognizes it.
    pub fn reason(&self) -> Option<Reason> {
        self.details.reason
    }

    /// The `hw` sentence. Treat it as untrusted plain text and keep it out of logs.
    pub fn message(&self) -> &str {
        &self.details.message
    }

    /// The network that was left out.
    pub fn network(&self) -> &str {
        &self.network
    }
}

impl<'de> Deserialize<'de> for FailedNetwork {
    fn deserialize<D: Deserializer<'de>>(decoder: D) -> Result<Self, D::Error> {
        #[derive(Deserialize)]
        struct Row {
            #[serde(flatten)]
            details: Details,
            #[serde(deserialize_with = "network")]
            network: String,
        }

        let Row { details, network } = Row::deserialize(decoder)?;
        if details.reason.is_some_and(|reason| !reason.of_server()) {
            return Err(de::Error::custom(
                "reason does not describe a network failure",
            ));
        }
        Ok(Self { details, network })
    }
}

impl fmt::Debug for FailedNetwork {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("FailedNetwork")
            .field("network", &self.network)
            .field("reason", &self.details.reason)
            .finish()
    }
}
