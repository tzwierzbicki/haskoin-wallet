//! The figures a screen derives from the data: the parts of a balance, the
//! balance after each transaction, the months of the summary, the period
//! of a report, the totals of a payment. Pure code, with unit tests.

use crate::model::{
    CoinState, Contact, Data, Direction, Line, Month, Network, Portfolio, Status, Time, Transaction,
};

/// What a portfolio holds on a network, in the parts of `hw balances -v`
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Balance {
    pub coins: usize,
    pub total: u64,
    pub spendable: u64,
    pub locked_by_tx: u64,
    pub locked_by_you: u64,
    pub locked_by_tag: u64,
    pub not_spendable_yet: u64,
}

impl Balance {
    /// What cannot be spent now, for any reason
    pub fn unspendable(self) -> u64 {
        self.total - self.spendable
    }
}

/// The balance of a portfolio on a network, from its coins
pub fn balance(portfolio: &Portfolio, network: Network) -> Balance {
    let mut balance = Balance::default();
    for coin in portfolio.coins.iter().filter(|c| c.network == network) {
        balance.coins += 1;
        balance.total += coin.amount;
        let part = match coin.state() {
            CoinState::Spendable => &mut balance.spendable,
            CoinState::LockedByTx => &mut balance.locked_by_tx,
            CoinState::LockedByYou => &mut balance.locked_by_you,
            CoinState::LockedByTag => &mut balance.locked_by_tag,
            CoinState::NotSpendableYet => &mut balance.not_spendable_yet,
        };
        *part += coin.amount;
    }
    balance
}

/// A row of the ledger: a transaction, and the balance after it. A
/// pending transaction has none: it does not count yet.
pub struct Entry<'a> {
    pub tx: &'a Transaction,
    pub balance: Option<u64>,
}

/// The ledger of a network, in the order of `hw txs`, the newest first
pub fn ledger(portfolio: &Portfolio, network: Network) -> Vec<Entry<'_>> {
    let txs = portfolio.ledger_order(network);
    let mut running: i64 = 0;
    let mut entries: Vec<Entry> = txs
        .into_iter()
        .rev()
        .map(|tx| {
            let balance = tx.counts().then(|| {
                running += tx.signed_amount();
                running.max(0) as u64
            });
            Entry { tx, balance }
        })
        .collect();
    entries.reverse();
    entries
}

/// The balance of a network from the transactions that count, before a time
fn balance_before(portfolio: &Portfolio, network: Network, end: Time, confirmed: bool) -> u64 {
    let sum: i64 = portfolio
        .transactions
        .iter()
        .filter(|tx| tx.network == network && tx.time < end)
        .filter(|tx| tx.counts() && (!confirmed || matches!(tx.status, Status::Confirmed(_))))
        .map(Transaction::signed_amount)
        .sum();
    sum.max(0) as u64
}

/// What moved in a span of time: the sums a month or a report gives
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Flows {
    pub transactions: usize,
    pub incoming: u64,
    /// What left, the fees included
    pub outgoing: u64,
    pub fees: u64,
}

impl Flows {
    fn add(&mut self, tx: &Transaction) {
        self.transactions += 1;
        match tx.direction {
            Direction::Incoming => self.incoming += tx.amount,
            Direction::Outgoing | Direction::Internal => {
                self.outgoing += tx.amount;
                self.fees += tx.fee;
            }
        }
    }
}

/// The figures of one month of the summary
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct MonthFigures {
    pub month: Month,
    pub flows: Flows,
    pub closing: u64,
}

/// The values of the scale lines of a bar chart whose tallest bar is
/// `top`: two or three steps of 1, 2 or 5 times a power of ten, the last
/// at or above `top`, which the bars are drawn to the scale of. None for
/// a chart with no bar.
pub fn chart_lines(top: u64) -> Vec<u64> {
    if top == 0 {
        return Vec::new();
    }
    let mut power = 1;
    loop {
        for step in [power, 2 * power, 5 * power] {
            let count = top.div_ceil(step);
            if count <= 3 {
                return (1..=count).map(|i| i * step).collect();
            }
        }
        power *= 10;
    }
}

/// The last `count` months up to the month of `now`, the oldest first,
/// from the month the portfolio was created at the earliest. Each counts
/// the transactions that count: pending ones wait.
pub fn monthly(
    portfolio: &Portfolio,
    network: Network,
    now: Time,
    count: usize,
) -> Vec<MonthFigures> {
    let first = Month::of(portfolio.created);
    let mut months = vec![Month::of(now)];
    while months.len() < count && months[0] > first {
        months.insert(0, months[0].previous());
    }
    months
        .into_iter()
        .map(|month| {
            let (start, end) = (month.start(), month.next().start());
            let mut flows = Flows::default();
            portfolio
                .transactions
                .iter()
                .filter(|tx| tx.network == network && tx.counts())
                .filter(|tx| tx.time >= start && tx.time < end)
                .for_each(|tx| flows.add(tx));
            MonthFigures {
                month,
                flows,
                closing: balance_before(portfolio, network, end, false),
            }
        })
        .collect()
}

/// The figures of an account statement: the balances at both ends of a
/// period, and what moved in it. A report counts confirmed transactions
/// only. A tag keeps the transactions that have it, or whose contact has
/// it; the balances stay those of the account.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Period {
    pub opening: u64,
    pub flows: Flows,
    pub closing: u64,
}

/// The figures of an account statement: the opening and closing balances
/// of a period, and the confirmed transactions between them, those of a
/// tag only when one is given
pub fn period(
    data: &Data,
    portfolio: &Portfolio,
    network: Network,
    (from, to): (Time, Time),
    tag: Option<&str>,
) -> Period {
    let mut flows = Flows::default();
    portfolio
        .transactions
        .iter()
        .filter(|tx| tx.network == network && matches!(tx.status, Status::Confirmed(_)))
        .filter(|tx| tx.time >= from && tx.time < to)
        .filter(|tx| tag.is_none_or(|tag| data.tags_of(tx).iter().any(|t| t == tag)))
        .for_each(|tx| flows.add(tx));
    Period {
        opening: balance_before(portfolio, network, from, true),
        flows,
        closing: balance_before(portfolio, network, to, true),
    }
}

/// What the addresses that have a tag held at a time, on a network: what
/// they received less what they spent, in confirmed transactions. A
/// balance statement for a tag holds these addresses only.
pub fn tagged_holdings(portfolio: &Portfolio, network: Network, until: Time, tag: &str) -> u64 {
    let tagged = |address: &str| {
        portfolio
            .address(address)
            .is_some_and(|a| a.network == network && a.tags.iter().any(|t| t == tag))
    };
    let (mut received, mut spent) = (0, 0);
    for tx in portfolio.transactions.iter().filter(|tx| {
        tx.network == network && matches!(tx.status, Status::Confirmed(_)) && tx.time < until
    }) {
        let sum = |lines: &[Line]| -> u64 {
            lines
                .iter()
                .filter(|l| tagged(&l.address))
                .map(|l| l.amount)
                .sum()
        };
        received += sum(&tx.to) + sum(&tx.change);
        spent += sum(&tx.from);
    }
    received.saturating_sub(spent)
}

/// What an address received and how many transactions involve it
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct AddressUse {
    pub received: u64,
    pub transactions: usize,
}

impl AddressUse {
    /// Whether any transaction pays the address or spends from it
    pub fn used(self) -> bool {
        self.transactions > 0
    }
}

/// What an address of the portfolio received, in the transactions that
/// count, and in how many it takes part
pub fn address_use(portfolio: &Portfolio, address: &str) -> AddressUse {
    let mut usage = AddressUse::default();
    for tx in portfolio.transactions.iter().filter(|tx| tx.counts()) {
        let paid: u64 = tx
            .to
            .iter()
            .chain(&tx.change)
            .filter(|line| line.address == address)
            .map(|line| line.amount)
            .sum();
        let spent = tx.from.iter().any(|line| line.address == address);
        if paid > 0 || spent {
            usage.transactions += 1;
            usage.received += paid;
        }
    }
    usage
}

/// The payments to or from a contact, the newest first. A pending
/// transaction is not a payment yet: only those the network has count,
/// unconfirmed or confirmed.
pub fn contact_payments<'a>(portfolio: &'a Portfolio, contact: &Contact) -> Vec<&'a Transaction> {
    let mut payments: Vec<&Transaction> = portfolio
        .transactions
        .iter()
        .filter(|tx| !tx.status.is_pending())
        .filter(|tx| tx.other_address() == Some(contact.address.as_str()))
        .collect();
    payments.sort_by(|a, b| b.time.cmp(&a.time));
    payments
}

/// How many payments a contact has, and the time of the last one
pub fn contact_use(portfolio: &Portfolio, contact: &Contact) -> (usize, Option<Time>) {
    let payments = contact_payments(portfolio, contact);
    (payments.len(), payments.first().map(|tx| tx.time))
}

/// Where a tag is used in the portfolio
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct TagUse {
    pub addresses: usize,
    pub contacts: usize,
    pub transactions: usize,
}

/// Where a tag is used: on addresses, contacts and transactions
pub fn tag_use(data: &Data, portfolio: &Portfolio, tag: &str) -> TagUse {
    let has = |tags: &[String]| tags.iter().any(|t| t == tag);
    TagUse {
        addresses: portfolio.addresses.iter().filter(|a| has(&a.tags)).count(),
        contacts: data.contacts.iter().filter(|c| has(&c.tags)).count(),
        transactions: portfolio
            .transactions
            .iter()
            .filter(|tx| has(&data.tags_of(tx)))
            .count(),
    }
}

/// The virtual size of a payment from one coin to some recipients, with
/// its change: a segwit input and outputs on Bitcoin, legacy ones on
/// Bitcoin Cash
pub fn payment_size(network: Network, recipients: usize) -> u64 {
    let outputs = recipients as u64 + 1;
    match network {
        // 11 vB of frame, a 68 vB input, 31 vB for each output
        Network::Btc => 79 + 31 * outputs,
        // 10 B of frame, a 148 B input, 34 B for each output
        Network::Bch => 158 + 34 * outputs,
    }
}

/// The totals of a payment, as at the bottom of an invoice
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct PaymentTotals {
    pub recipients: u64,
    pub size: u64,
    pub rate: u64,
    pub fee: u64,
    pub total: u64,
    /// The total balance once the payment leaves, or None when the
    /// payment needs more than the spendable coins
    pub balance_after: Option<u64>,
}

/// The totals of a payment as the form fills it: the fee is the rate
/// times the size; there is no balance after a payment beyond the
/// spendable coins
pub fn payment_totals(
    network: Network,
    amounts: &[u64],
    rate: u64,
    holdings: Balance,
) -> PaymentTotals {
    let recipients: u64 = amounts.iter().sum();
    let size = payment_size(network, amounts.len().max(1));
    let fee = size * rate;
    let total = recipients + fee;
    PaymentTotals {
        recipients,
        size,
        rate,
        fee,
        total,
        balance_after: (total <= holdings.spendable).then(|| holdings.total - total),
    }
}

/// The largest amount a recipient can get: the spendable coins, less the
/// fee and what the other recipients get
pub fn max_amount(network: Network, others: &[u64], rate: u64, spendable: u64) -> u64 {
    let fee = payment_size(network, others.len() + 1) * rate;
    spendable.saturating_sub(fee + others.iter().sum::<u64>())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::model::{Address, Coin, Line, Lock};

    const ME: &str = "bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc";
    const SHOP: &str = "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo";

    fn tx(id: &str, time: Time, direction: Direction, amount: u64, status: Status) -> Transaction {
        let fee = if direction == Direction::Incoming {
            0
        } else {
            1_000
        };
        let (to, from) = match direction {
            Direction::Incoming => (ME, SHOP),
            _ => (SHOP, ME),
        };
        let line = |address: &str| Line {
            address: address.into(),
            amount,
            path: None,
        };
        Transaction {
            id: id.into(),
            network: Network::Btc,
            time,
            direction,
            amount,
            fee,
            vsize: 141,
            status,
            label: None,
            tags: Vec::new(),
            kinds: Vec::new(),
            lock_time: 0,
            to: vec![line(to)],
            change: Vec::new(),
            from: vec![line(from)],
        }
    }

    fn coin(amount: u64, path: &str, confirmations: u32, lock: Lock) -> Coin {
        Coin {
            txid: "a16ab47fec4dadea83515835516e9240df6507475dd0f0c8cd4eba835cfd080e".into(),
            index: 0,
            network: Network::Btc,
            amount,
            address: ME.into(),
            path: path.into(),
            confirmations,
            lock,
        }
    }

    /// A portfolio created on 20 September: 100000 sat in on 1 October,
    /// 30000 sat out on 5 November (its 1000 sat fee included), 50000 sat
    /// in on 2 December, and a pending payment of 20000 sat on 3 December
    fn portfolio() -> Portfolio {
        let day = |month, day| Time::at(2026, month, day, 12, 0);
        Portfolio {
            name: "portfolio0".into(),
            description: None,
            created: day(9, 20),
            networks: vec![Network::Btc],
            transactions: vec![
                tx(
                    "aa",
                    day(10, 1),
                    Direction::Incoming,
                    100_000,
                    Status::Confirmed(9),
                ),
                tx(
                    "bb",
                    day(11, 5),
                    Direction::Outgoing,
                    30_000,
                    Status::Confirmed(5),
                ),
                tx(
                    "cc",
                    day(12, 2),
                    Direction::Incoming,
                    50_000,
                    Status::Unconfirmed,
                ),
                tx(
                    "dd",
                    day(12, 3),
                    Direction::Outgoing,
                    20_000,
                    Status::NotSigned,
                ),
            ],
            coins: vec![
                coin(40_000, "bip84/0/0", 9, Lock::Free),
                coin(30_000, "bip84/1/0", 5, Lock::ByPending("dd".into())),
                coin(50_000, "bip84/0/1", 0, Lock::Free),
                coin(2_000, "bip84/0/2", 9, Lock::ByUser),
            ],
            addresses: Vec::new(),
            synced: day(12, 3),
        }
    }

    fn data() -> Data {
        Data {
            wallets: Vec::new(),
            tags: Vec::new(),
            contacts: Vec::new(),
            tips: vec![(Network::Btc, 975_310)],
            now: Time::at(2026, 12, 22, 10, 42),
        }
    }

    #[test]
    fn a_balance_splits_the_coins_by_what_locks_them() {
        let balance = balance(&portfolio(), Network::Btc);
        assert_eq!(
            balance,
            Balance {
                coins: 4,
                // 40000 + 30000 + 50000 + 2000
                total: 122_000,
                spendable: 40_000,
                locked_by_tx: 30_000,
                locked_by_you: 2_000,
                locked_by_tag: 0,
                // an unconfirmed payment from others
                not_spendable_yet: 50_000,
            }
        );
    }

    #[test]
    fn the_unspendable_part_is_the_total_less_the_spendable_part() {
        // 122000 − 40000 = 82000
        assert_eq!(balance(&portfolio(), Network::Btc).unspendable(), 82_000);
    }

    #[test]
    fn the_ledger_lists_the_newest_first_with_the_balance_after_each() {
        let portfolio = portfolio();
        let rows: Vec<(&str, Option<u64>)> = ledger(&portfolio, Network::Btc)
            .iter()
            .map(|e| (e.tx.id.as_str(), e.balance))
            .collect();
        assert_eq!(
            rows,
            vec![
                // pending: no balance
                ("dd", None),
                // 70000 + 50000
                ("cc", Some(120_000)),
                // 100000 − 30000
                ("bb", Some(70_000)),
                ("aa", Some(100_000)),
            ]
        );
    }

    #[test]
    fn the_months_start_at_the_creation_of_the_portfolio() {
        let months = monthly(&portfolio(), Network::Btc, data().now, 6);
        let names: Vec<u32> = months.iter().map(|m| m.month.month).collect();
        assert_eq!(names, vec![9, 10, 11, 12]);
    }

    #[test]
    fn a_month_sums_what_came_in_and_went_out_and_closes_on_its_balance() {
        let months = monthly(&portfolio(), Network::Btc, data().now, 6);
        assert_eq!(
            months[2],
            MonthFigures {
                month: Month {
                    year: 2026,
                    month: 11
                },
                flows: Flows {
                    transactions: 1,
                    incoming: 0,
                    outgoing: 30_000,
                    fees: 1_000,
                },
                // 100000 − 30000
                closing: 70_000,
            }
        );
    }

    #[test]
    fn a_month_leaves_out_a_pending_payment() {
        let months = monthly(&portfolio(), Network::Btc, data().now, 6);
        // December: the unconfirmed 50000 in, not the pending 20000 out
        assert_eq!(months[3].flows.transactions, 1);
        assert_eq!(months[3].flows.outgoing, 0);
        // 70000 + 50000
        assert_eq!(months[3].closing, 120_000);
    }

    #[test]
    fn six_months_at_most_are_shown() {
        let mut portfolio = portfolio();
        portfolio.created = Time::at(2025, 1, 1, 0, 0);
        let months = monthly(&portfolio, Network::Btc, data().now, 6);
        let names: Vec<u32> = months.iter().map(|m| m.month.month).collect();
        assert_eq!(names, vec![7, 8, 9, 10, 11, 12]);
    }

    #[test]
    fn the_scale_of_a_chart_takes_the_smallest_step_that_needs_three_lines_at_most() {
        // 3500000 sat: steps of 1000000 need 4 lines, steps of 2000000 two
        assert_eq!(chart_lines(3_500_000), vec![2_000_000, 4_000_000]);
    }

    #[test]
    fn the_last_line_of_a_chart_may_be_its_tallest_bar() {
        // 600000 sat in steps of 200000
        assert_eq!(chart_lines(600_000), vec![200_000, 400_000, 600_000]);
    }

    #[test]
    fn a_chart_with_no_bar_has_no_scale_line() {
        assert_eq!(chart_lines(0), Vec::<u64>::new());
    }

    #[test]
    fn a_report_counts_confirmed_transactions_only() {
        let from = Time::at(2026, 11, 1, 0, 0);
        let to = Time::at(2027, 1, 1, 0, 0);
        let period = period(&data(), &portfolio(), Network::Btc, (from, to), None);
        assert_eq!(
            period,
            Period {
                opening: 100_000,
                flows: Flows {
                    transactions: 1,
                    incoming: 0,
                    outgoing: 30_000,
                    fees: 1_000,
                },
                // the unconfirmed 50000 is left out: 100000 − 30000
                closing: 70_000,
            }
        );
    }

    /// The fixture, with its address ME tagged savings
    fn tagged_portfolio() -> Portfolio {
        let mut portfolio = portfolio();
        portfolio.addresses.push(Address {
            address: ME.into(),
            network: Network::Btc,
            path: "bip84/0/0".into(),
            label: None,
            tags: vec!["savings".into()],
        });
        portfolio
    }

    #[test]
    fn a_tag_holds_what_its_addresses_received_less_what_they_spent() {
        let end = Time::at(2026, 12, 31, 0, 0);
        // aa pays 100000 to ME, bb spends 30000 from it, cc is not
        // confirmed: 100000 − 30000 = 70000
        assert_eq!(
            tagged_holdings(&tagged_portfolio(), Network::Btc, end, "savings"),
            70_000
        );
    }

    #[test]
    fn a_tag_holds_only_what_came_before_the_end_of_the_day() {
        // Only aa, of 1 October, is before the end of 31 October
        let end = Time::at(2026, 11, 1, 0, 0);
        assert_eq!(
            tagged_holdings(&tagged_portfolio(), Network::Btc, end, "savings"),
            100_000
        );
    }

    #[test]
    fn a_tag_that_no_address_has_holds_nothing() {
        let end = Time::at(2026, 12, 31, 0, 0);
        assert_eq!(
            tagged_holdings(&tagged_portfolio(), Network::Btc, end, "rent"),
            0
        );
    }

    #[test]
    fn a_report_for_a_tag_keeps_the_balances_of_the_account() {
        let from = Time::at(2026, 11, 1, 0, 0);
        let to = Time::at(2027, 1, 1, 0, 0);
        let period = period(
            &data(),
            &portfolio(),
            Network::Btc,
            (from, to),
            Some("rent"),
        );
        assert_eq!(period.flows, Flows::default());
        assert_eq!((period.opening, period.closing), (100_000, 70_000));
    }

    #[test]
    fn an_address_counts_what_it_received_and_its_transactions() {
        assert_eq!(
            address_use(&portfolio(), ME),
            AddressUse {
                // 100000 + 50000 in; the payment of 30000 spends from it
                received: 150_000,
                transactions: 3,
            }
        );
    }

    #[test]
    fn a_contact_counts_the_payments_the_network_has_and_not_a_pending_one() {
        let shop = Contact {
            name: "Shop".into(),
            address: SHOP.into(),
            network: Network::Btc,
            tags: Vec::new(),
        };
        // aa, bb and the unconfirmed cc pay or come from the shop; the
        // pending dd of 3 December does not count
        assert_eq!(
            contact_use(&portfolio(), &shop),
            (3, Some(Time::at(2026, 12, 2, 12, 0)))
        );
    }

    #[test]
    fn a_segwit_payment_to_one_recipient_is_141_vbytes() {
        // 79 + 31 × 2 outputs = 141
        assert_eq!(payment_size(Network::Btc, 1), 141);
    }

    #[test]
    fn a_bitcoin_cash_payment_to_two_recipients_is_260_bytes() {
        // 158 + 34 × 3 outputs = 260
        assert_eq!(payment_size(Network::Bch, 2), 260);
    }

    #[test]
    fn the_totals_of_a_payment_add_its_fee_to_what_the_recipients_get() {
        let holdings = balance(&portfolio(), Network::Btc);
        let totals = payment_totals(Network::Btc, &[20_000, 5_000], 6, holdings);
        assert_eq!(
            totals,
            PaymentTotals {
                recipients: 25_000,
                // 79 + 31 × 3 outputs = 172 vB
                size: 172,
                rate: 6,
                // 172 vB × 6 sat/vB = 1032
                fee: 1_032,
                // 25000 + 1032
                total: 26_032,
                // 122000 − 26032
                balance_after: Some(95_968),
            }
        );
    }

    #[test]
    fn a_payment_beyond_the_spendable_coins_has_no_balance_after() {
        let holdings = balance(&portfolio(), Network::Btc);
        // 40000 sat are spendable; 79 + 31 × 2 outputs = 141 vB × 6 sat/vB
        // = 846 of fee; 39500 + 846 = 40346 is more
        let totals = payment_totals(Network::Btc, &[39_500], 6, holdings);
        assert_eq!(totals.balance_after, None);
    }

    #[test]
    fn the_max_amount_leaves_the_fee_and_the_other_recipients() {
        // 79 + 31 × 3 outputs = 172 vB × 6 sat/vB = 1032;
        // 40000 − 1032 − 5000 = 33968
        assert_eq!(max_amount(Network::Btc, &[5_000], 6, 40_000), 33_968);
    }
}
