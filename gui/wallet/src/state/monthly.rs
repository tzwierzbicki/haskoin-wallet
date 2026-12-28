//! Figures for the overview, scoped to a single network. These are display
//! inputs, not a proposed JSON format. Only hw can supply statement figures.

#[derive(Default)]
pub struct Summary {
    /// Up to six calendar months, oldest first. Keep gaps in the series.
    pub months: Vec<Month>,
    /// Complete balance history including both endpoints, or empty if unknown.
    pub history: Vec<BalancePoint>,
}

#[derive(Clone)]
pub struct Month {
    pub year: u16,
    pub month: u8,
    /// None means incomplete coverage. A quiet month has known figures.
    pub figures: Option<MonthFigures>,
}

#[derive(Clone)]
pub struct MonthFigures {
    pub transactions: u64,
    pub incoming: u64,
    /// Includes fees paid by this portfolio.
    pub outgoing: u64,
    pub fees: u64,
    pub closing: u64,
}

pub struct BalancePoint {
    pub time: i64,
    pub balance: u64,
}
