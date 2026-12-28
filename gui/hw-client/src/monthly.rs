//! Statement figures and daily balance changes from the active portfolio.

use std::cmp::Ordering;
use std::collections::{BTreeMap, HashSet};
use std::fmt;
use std::str::FromStr;

use serde::{Deserialize, Deserializer};

use crate::{Client, Error, PortfolioRef, valid_network, wire::nullable};

const DEFAULT_MONTHS: usize = 6;

/// Monthly activity and all confirmed balance changes for a synced network.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Summary {
    pub months: Vec<Month>,
    /// A balance holds until the next point, or through the last sync.
    pub balances: Vec<BalancePoint>,
    /// The local day of the block this portfolio last synced to.
    pub through: Day,
    pub unconfirmed: Unconfirmed,
}

/// How much `hw` knows about a calendar month.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Month {
    pub year: u16,
    pub month: u8,
    /// Absent when the last sync reached a block before this month.
    pub figures: Option<MonthFigures>,
    /// The figures stop partway through this month at the last sync.
    pub partial: bool,
}

/// Confirmed activity in a month, in satoshis apart from the count.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct MonthFigures {
    pub transactions: u64,
    pub incoming: u64,
    /// Includes fees paid by this portfolio.
    pub outgoing: u64,
    pub fees: u64,
    pub closing: u64,
}

/// The confirmed balance in satoshis at the end of a local day.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct BalancePoint {
    pub day: Day,
    pub balance: u64,
}

/// The count and signed amount in satoshis left out of the confirmed figures.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq)]
pub struct Unconfirmed {
    pub count: u64,
    pub amount: i64,
}

/// A Gregorian calendar day as written by `hw`, with no time zone attached.
#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub struct Day {
    year: u16,
    month: u8,
    day: u8,
}

impl Day {
    /// Count calendar days from 0001-01-01, which is day 1.
    pub fn ordinal(self) -> i64 {
        let years = i64::from(self.year) - 1;
        let days = 365 * years + years / 4 - years / 100 + years / 400;
        let before_month: i64 = (1..self.month)
            .map(|month| i64::from(month_length(self.year, month)))
            .sum();
        days + before_month + i64::from(self.day)
    }
}

fn month_length(year: u16, month: u8) -> u8 {
    match month {
        2 if year.is_multiple_of(4) && (!year.is_multiple_of(100) || year.is_multiple_of(400)) => {
            29
        }
        2 => 28,
        4 | 6 | 9 | 11 => 30,
        _ => 31,
    }
}

/// A string that is not a calendar day in `YYYY-MM-DD` form.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct ParseDayError;

impl fmt::Display for ParseDayError {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.write_str("Expected a calendar day in YYYY-MM-DD form.")
    }
}

impl std::error::Error for ParseDayError {}

impl FromStr for Day {
    type Err = ParseDayError;

    fn from_str(text: &str) -> Result<Self, Self::Err> {
        let (year, tail) = text.split_once('-').ok_or(ParseDayError)?;
        let (month, day) = tail.split_once('-').ok_or(ParseDayError)?;
        if year.len() != 4
            || month.len() != 2
            || day.len() != 2
            || ![year, month, day]
                .iter()
                .all(|part| part.bytes().all(|byte| byte.is_ascii_digit()))
        {
            return Err(ParseDayError);
        }
        let year = year.parse().map_err(|_| ParseDayError)?;
        let month = month.parse().map_err(|_| ParseDayError)?;
        let day = day.parse().map_err(|_| ParseDayError)?;
        if year == 0
            || !(1..=12).contains(&month)
            || !(1..=month_length(year, month)).contains(&day)
        {
            return Err(ParseDayError);
        }
        Ok(Self { year, month, day })
    }
}

impl fmt::Display for Day {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(out, "{:04}-{:02}-{:02}", self.year, self.month, self.day)
    }
}

impl<'de> Deserialize<'de> for Day {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        String::deserialize(deserializer)?
            .parse()
            .map_err(serde::de::Error::custom)
    }
}

// Decode the typed groups directly. hw writes "type" after the balance series.
#[derive(Deserialize)]
struct ActivityReply {
    #[serde(rename = "type")]
    kind: String,
    groups: Vec<ActivityGroup>,
}

#[derive(Deserialize)]
struct ActivityGroup {
    #[serde(flatten)]
    portfolio: PortfolioRef,
    network: String,
    synced: bool,
    months: Vec<MonthReply>,
    balances: Vec<BalancePoint>,
    #[serde(deserialize_with = "nullable")]
    through: Option<Day>,
    #[serde(deserialize_with = "nullable")]
    unconfirmed: Option<Unconfirmed>,
}

#[derive(Deserialize, PartialEq, Eq)]
#[serde(rename_all = "lowercase")]
enum Coverage {
    Whole,
    Partial,
    None,
}

#[derive(Deserialize)]
struct MonthReply {
    year: u16,
    month: u8,
    coverage: Coverage,
    #[serde(default, deserialize_with = "present_amount")]
    transactions: Option<u64>,
    #[serde(default, deserialize_with = "present_amount")]
    incoming: Option<u64>,
    #[serde(default, deserialize_with = "present_amount")]
    outgoing: Option<u64>,
    #[serde(default, deserialize_with = "present_amount")]
    fees: Option<u64>,
    #[serde(default, deserialize_with = "present_amount")]
    closing: Option<u64>,
}

fn present_amount<'de, D: Deserializer<'de>>(deserializer: D) -> Result<Option<u64>, D::Error> {
    u64::deserialize(deserializer).map(Some)
}

impl MonthReply {
    fn into_month(self, through: Day) -> Option<Month> {
        if !(1..=9999).contains(&self.year) || !(1..=12).contains(&self.month) {
            return None;
        }
        let expected = match (self.year, self.month).cmp(&(through.year, through.month)) {
            Ordering::Less => Coverage::Whole,
            Ordering::Equal => Coverage::Partial,
            Ordering::Greater => Coverage::None,
        };
        if self.coverage != expected {
            return None;
        }
        let figures = match (
            self.transactions,
            self.incoming,
            self.outgoing,
            self.fees,
            self.closing,
        ) {
            (None, None, None, None, None) if self.coverage == Coverage::None => None,
            (Some(transactions), Some(incoming), Some(outgoing), Some(fees), Some(closing))
                if self.coverage != Coverage::None =>
            {
                Some(MonthFigures {
                    transactions,
                    incoming,
                    outgoing,
                    fees,
                    closing,
                })
            }
            _ => return None,
        };
        Some(Month {
            year: self.year,
            month: self.month,
            figures,
            partial: self.coverage == Coverage::Partial,
        })
    }
}

impl Month {
    fn ordinal(&self) -> u32 {
        u32::from(self.year) * 12 + u32::from(self.month)
    }
}

fn invalid_activity() -> Error {
    Error::InvalidResponse {
        command: "activity",
    }
}

impl ActivityGroup {
    fn into_summary(self) -> Result<Option<Summary>, Error> {
        let (through, unconfirmed) = match (self.synced, self.through, self.unconfirmed) {
            (true, Some(through), Some(unconfirmed)) => (through, unconfirmed),
            (false, None, None) if self.months.is_empty() && self.balances.is_empty() => {
                return Ok(None);
            }
            _ => return Err(invalid_activity()),
        };
        let months = self
            .months
            .into_iter()
            .map(|month| month.into_month(through))
            .collect::<Option<Vec<_>>>()
            .ok_or_else(invalid_activity)?;
        if !(1..=DEFAULT_MONTHS).contains(&months.len())
            || months
                .windows(2)
                .any(|pair| pair[0].ordinal() + 1 != pair[1].ordinal())
            || self
                .balances
                .last()
                .is_some_and(|point| point.day > through)
            || self
                .balances
                .windows(2)
                .any(|pair| pair[0].day >= pair[1].day)
        {
            return Err(invalid_activity());
        }
        Ok(Some(Summary {
            months,
            balances: self.balances,
            through,
            unconfirmed,
        }))
    }
}

impl Client {
    /// Read the monthly figures for the active portfolio's expected synced networks.
    /// A network without transaction rows can be absent from the result.
    /// An explicit unsynced group for a requested network invalidates the read.
    /// An empty network scope runs no commands.
    pub fn monthly(
        &self,
        wallet: u64,
        portfolio: u64,
        networks: &[&str],
    ) -> Result<BTreeMap<String, Summary>, Error> {
        let mut summaries = BTreeMap::new();
        if networks.is_empty() {
            return Ok(summaries);
        }
        if networks.iter().any(|name| !valid_network(name)) {
            return Err(Error::InvalidNetwork);
        }

        let requested = PortfolioRef { wallet, portfolio };
        self.require_active(requested)?;
        let ActivityReply { kind, groups } = self.run("activity", &[])?;
        self.require_active(requested)?;
        if kind != "activity" {
            return Err(invalid_activity());
        }

        let mut seen = HashSet::new();
        for group in groups {
            let network = group.network.clone();
            if group.portfolio != requested
                || !valid_network(&network)
                || !seen.insert(network.clone())
            {
                return Err(invalid_activity());
            }
            let summary = group.into_summary()?;
            if networks.contains(&network.as_str()) {
                summaries.insert(network, summary.ok_or_else(invalid_activity)?);
            }
        }
        Ok(summaries)
    }
}
