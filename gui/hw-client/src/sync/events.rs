//! The flushed event lines of `hw sync --json --events`.

use serde::Deserialize;

use crate::{
    Error, PortfolioRef,
    failure::{message, valid_message},
    valid_network,
};

/// An update from a running sync. Sentences are untrusted plain text.
pub enum SyncEvent {
    Progress(Progress),
    Notice(String),
    Question(ScanQuestion),
}

/// One step in the sync of a network or a portfolio on that network.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Progress {
    pub network: String,
    pub scope: Option<PortfolioRef>,
    pub step: SyncStep,
}

/// Counts apply only to one invocation of a step.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum SyncStep {
    CheckingHealth,
    CheckingStore,
    LookingForAddresses { found: u64 },
    ReadingBalances { done: u64, total: u64 },
    ListingTransactions { done: u64, total: u64 },
    FetchingTransactions { done: u64, total: u64 },
    ReadingCoins { done: u64, total: u64 },
    FetchingRawTransactions { done: u64, total: u64 },
    SendingAgain,
}

/// The question an address scan asks before looking farther on one chain.
#[derive(Clone, Deserialize)]
pub struct ScanQuestion {
    pub id: u64,
    pub wallet: u64,
    pub portfolio: u64,
    pub network: String,
    #[serde(rename = "type")]
    pub account_type: String,
    pub derivation: String,
    pub internal: bool,
    pub discovered: u64,
    pub context: Vec<String>,
    pub question: String,
}

#[derive(Deserialize)]
#[serde(tag = "event", rename_all = "lowercase")]
enum Incoming {
    Progress {
        operation: String,
        network: String,
        wallet: Option<u64>,
        portfolio: Option<u64>,
        #[serde(flatten)]
        step: Step,
    },
    Notice {
        #[serde(deserialize_with = "message")]
        text: String,
    },
    Question {
        kind: String,
        answers: Vec<String>,
        default: String,
        #[serde(flatten)]
        question: ScanQuestion,
    },
    #[serde(other)]
    Unknown,
}

#[derive(Deserialize)]
#[serde(tag = "step", rename_all = "lowercase")]
enum Step {
    CheckingHealth,
    CheckingStore,
    LookingForAddresses {
        found: u64,
    },
    ReadingBalances {
        done: u64,
        total: u64,
    },
    ListingTransactions {
        done: u64,
        total: u64,
    },
    FetchingTransactions {
        done: u64,
        total: u64,
    },
    ReadingCoins {
        done: u64,
        total: u64,
    },
    FetchingRawTransactions {
        done: u64,
        total: u64,
    },
    SendingAgain,
    #[serde(other)]
    Unknown,
}

pub(super) const INVALID_EVENT: Error = Error::InvalidResponse { command: "sync" };

impl SyncEvent {
    pub(super) fn decode(line: &[u8]) -> Result<Option<Self>, Error> {
        match serde_json::from_slice(line).map_err(|_| INVALID_EVENT)? {
            Incoming::Unknown => Ok(None),
            Incoming::Notice { text } => Ok(Some(Self::Notice(text))),
            Incoming::Question {
                kind,
                answers,
                default,
                question,
            } => {
                if kind != "scanlimit"
                    || answers != ["yes", "no"]
                    || default != "no"
                    || !question.is_valid()
                {
                    return Err(INVALID_EVENT);
                }
                Ok(Some(Self::Question(question)))
            }
            Incoming::Progress {
                operation,
                network,
                wallet,
                portfolio,
                step,
            } => {
                let Some(step) = step.decode()? else {
                    return Ok(None);
                };
                if operation != "sync" || !valid_network(&network) {
                    return Err(INVALID_EVENT);
                }
                let scope = match (wallet, portfolio, &step) {
                    (None, None, SyncStep::CheckingHealth) => None,
                    (Some(wallet), Some(portfolio), step) if *step != SyncStep::CheckingHealth => {
                        Some(PortfolioRef { wallet, portfolio })
                    }
                    _ => return Err(INVALID_EVENT),
                };
                Ok(Some(Self::Progress(Progress {
                    network,
                    scope,
                    step,
                })))
            }
        }
    }
}

impl Step {
    fn decode(self) -> Result<Option<SyncStep>, Error> {
        let step = match self {
            Self::CheckingHealth => SyncStep::CheckingHealth,
            Self::CheckingStore => SyncStep::CheckingStore,
            Self::LookingForAddresses { found } => SyncStep::LookingForAddresses { found },
            Self::ReadingBalances { done, total } => SyncStep::ReadingBalances { done, total },
            Self::ListingTransactions { done, total } => {
                SyncStep::ListingTransactions { done, total }
            }
            Self::FetchingTransactions { done, total } => {
                SyncStep::FetchingTransactions { done, total }
            }
            Self::ReadingCoins { done, total } => SyncStep::ReadingCoins { done, total },
            Self::FetchingRawTransactions { done, total } => {
                SyncStep::FetchingRawTransactions { done, total }
            }
            Self::SendingAgain => SyncStep::SendingAgain,
            Self::Unknown => return Ok(None),
        };
        match step {
            SyncStep::ReadingBalances { done, total }
            | SyncStep::ListingTransactions { done, total }
            | SyncStep::FetchingTransactions { done, total }
            | SyncStep::ReadingCoins { done, total }
            | SyncStep::FetchingRawTransactions { done, total }
                if done > total || total == 0 =>
            {
                Err(INVALID_EVENT)
            }
            _ => Ok(Some(step)),
        }
    }
}

impl ScanQuestion {
    fn is_valid(&self) -> bool {
        let purpose = match self.account_type.as_str() {
            "bip44" => "/44'/",
            "bip84" => "/84'/",
            _ => return false,
        };
        let path = self
            .derivation
            .strip_prefix(purpose)
            .and_then(|path| path.split_once('/'));
        let hardened_index = |part: &str| {
            part.strip_suffix('\'').is_some_and(|digits| {
                digits.as_bytes().iter().all(u8::is_ascii_digit)
                    && digits.parse::<u32>().is_ok_and(|index| index < (1 << 31))
            })
        };
        self.id != 0
            && self.discovered != 0
            && valid_network(&self.network)
            && path.is_some_and(|(coin, account)| hardened_index(coin) && hardened_index(account))
            && !self.context.is_empty()
            && self.context.iter().all(|text| valid_message(text))
            && valid_message(&self.question)
    }
}
