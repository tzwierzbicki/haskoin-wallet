//! Keep hw's reason until the view chooses a recovery action. Only the
//! validated command message is for display. Never copy it to a log.

use hw_client::{Error, Reason};
use std::io::ErrorKind;

#[derive(Debug)]
pub enum Problem {
    Wallet(Error),
    Local(&'static str),
}

impl From<Error> for Problem {
    fn from(error: Error) -> Self {
        Self::Wallet(error)
    }
}

impl From<&'static str> for Problem {
    fn from(message: &'static str) -> Self {
        Self::Local(message)
    }
}

impl Problem {
    pub fn missing_hw(&self) -> bool {
        matches!(
            self,
            Self::Wallet(Error::Process {
                kind: ErrorKind::NotFound,
                ..
            })
        )
    }

    pub fn reason(&self) -> Option<Reason> {
        match self {
            Self::Wallet(error) => error.reason(),
            Self::Local(_) => None,
        }
    }

    pub fn detail(&self) -> String {
        match self {
            Self::Wallet(error) => error
                .message()
                .map_or_else(|| error.to_string(), str::to_owned),
            Self::Local(message) => (*message).into(),
        }
    }
}
