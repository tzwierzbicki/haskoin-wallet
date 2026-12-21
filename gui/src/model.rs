//! The data the screens show, as plain types, and the pure rules that
//! derive what a screen needs from it (balances, filters, what needs the
//! user). Later, these types are decoded from the JSON answers of `hw`.

use std::collections::BTreeMap;

/// A network of a portfolio. The prototype has the two main ones; the
/// others appear only in Preferences.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Network {
    Btc,
    Bch,
}

impl Network {
    pub const ALL: [Network; 2] = [Network::Btc, Network::Bch];

    pub fn name(self) -> &'static str {
        match self {
            Network::Btc => "btc",
            Network::Bch => "bch",
        }
    }

    /// The name of the whole coin: btc on Bitcoin, bch on Bitcoin Cash
    pub fn coin(self) -> &'static str {
        self.name()
    }

    pub fn chain(self) -> &'static str {
        match self {
            Network::Btc => "Bitcoin",
            Network::Bch => "Bitcoin Cash",
        }
    }

    /// The account kinds hw keeps on the network. Bitcoin Cash has no
    /// segwit, so it has bip44 alone.
    pub fn kinds(self) -> &'static [Kind] {
        match self {
            Network::Btc => &[Kind::Bip84, Kind::Bip44],
            Network::Bch => &[Kind::Bip44],
        }
    }
}

/// The kind of an account: legacy addresses (1…) or segwit ones (bc1…)
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Kind {
    Bip44,
    Bip84,
}

impl Kind {
    pub fn name(self) -> &'static str {
        match self {
            Kind::Bip44 => "bip44",
            Kind::Bip84 => "bip84",
        }
    }
}

/// The unit amounts are shown in. A whole coin has 8 decimals and a bit
/// 2; there is no mBTC.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Unit {
    Coin,
    Bit,
    Sat,
}

impl Unit {
    pub const ALL: [Unit; 3] = [Unit::Coin, Unit::Bit, Unit::Sat];

    /// The unit after this one, for a click on an amount
    pub fn next(self) -> Unit {
        match self {
            Unit::Coin => Unit::Bit,
            Unit::Bit => Unit::Sat,
            Unit::Sat => Unit::Coin,
        }
    }
}

/// A local wall-clock time, in seconds since 1 January 1970. The
/// prototype has no time zones: every time is on the clock of the computer.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub struct Time(pub i64);

impl Time {
    pub fn at(year: i64, month: u32, day: u32, hour: u32, minute: u32) -> Time {
        let days = days_from_civil(year, month, day);
        Time(days * 86_400 + i64::from(hour) * 3_600 + i64::from(minute) * 60)
    }

    /// The day count since 1 January 1970
    pub fn day(self) -> i64 {
        self.0.div_euclid(86_400)
    }

    /// The year, month (1–12) and day (1–31)
    pub fn date(self) -> (i64, u32, u32) {
        civil_from_days(self.day())
    }

    /// The hour, minute and second
    pub fn clock(self) -> (u32, u32, u32) {
        let s = self.0.rem_euclid(86_400) as u32;
        (s / 3_600, s / 60 % 60, s % 60)
    }

    /// The day of the week, 0 for Monday
    pub fn weekday(self) -> u32 {
        // 1 January 1970 was a Thursday, day 3 from Monday
        (self.day() + 3).rem_euclid(7) as u32
    }
}

// The proleptic Gregorian calendar, after Howard Hinnant's algorithms of
// "chrono-Compatible Low-Level Date Algorithms".
fn days_from_civil(year: i64, month: u32, day: u32) -> i64 {
    let y = if month <= 2 { year - 1 } else { year };
    let era = y.div_euclid(400);
    let yoe = y - era * 400;
    let m = i64::from(month);
    let doy = (153 * (if m > 2 { m - 3 } else { m + 9 }) + 2) / 5 + i64::from(day) - 1;
    let doe = yoe * 365 + yoe / 4 - yoe / 100 + doy;
    era * 146_097 + doe - 719_468
}

fn civil_from_days(days: i64) -> (i64, u32, u32) {
    let z = days + 719_468;
    let era = z.div_euclid(146_097);
    let doe = z - era * 146_097;
    let yoe = (doe - doe / 1_460 + doe / 36_524 - doe / 146_096) / 365;
    let doy = doe - (365 * yoe + yoe / 4 - yoe / 100);
    let mp = (5 * doy + 2) / 153;
    let day = (doy - (153 * mp + 2) / 5 + 1) as u32;
    let month = if mp < 10 { mp + 3 } else { mp - 9 } as u32;
    let year = yoe + era * 400 + i64::from(month <= 2);
    (year, month, day)
}

/// The colour of a tag, one of a palette that reads well in light and
/// dark styles (each has a class of `style.css`)
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Colour {
    Green,
    Orange,
    Purple,
    Pink,
    Teal,
}

impl Colour {
    pub fn css_class(self) -> &'static str {
        match self {
            Colour::Green => "tag-green",
            Colour::Orange => "tag-orange",
            Colour::Purple => "tag-purple",
            Colour::Pink => "tag-pink",
            Colour::Teal => "tag-teal",
        }
    }
}

#[derive(Clone, Debug)]
pub struct Tag {
    pub name: String,
    pub colour: Colour,
    /// A tag that locks the coins at its addresses, until `--unlock-coins`
    pub locks_coins: bool,
    /// How many addresses of the active portfolio have it
    pub addresses: usize,
}

#[derive(Clone, Debug)]
pub struct Contact {
    pub name: String,
    pub address: String,
    pub network: Network,
    pub tags: Vec<String>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Direction {
    Incoming,
    Outgoing,
}

/// Where a transaction is: in a block, waiting for one, or pending in the
/// wallet before the network has it
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Status {
    Confirmed(u32),
    Unconfirmed,
    /// Pending: prepared and not signed, with a nosigHash and no txid yet
    NotSigned,
    /// Pending: signed, not sent to the network
    Signed,
}

impl Status {
    pub fn is_pending(self) -> bool {
        matches!(self, Status::NotSigned | Status::Signed)
    }
}

/// An output or an input of a transaction, as the transaction view lists it
#[derive(Clone, Debug)]
pub struct Line {
    pub address: String,
    pub amount: u64,
    /// The path of an address of the portfolio, as bip84/0/3
    pub path: Option<String>,
}

#[derive(Clone, Debug)]
pub struct Transaction {
    /// The txid, or the nosigHash of a transaction not signed yet
    pub id: String,
    pub network: Network,
    pub time: Time,
    pub direction: Direction,
    /// What the portfolio gains or loses, the fee included
    pub amount: u64,
    pub fee: u64,
    pub vsize: u64,
    pub status: Status,
    pub label: Option<String>,
    pub tags: Vec<String>,
    pub kinds: Vec<Kind>,
    pub lock_time: u32,
    pub to: Vec<Line>,
    pub change: Vec<Line>,
    pub from: Vec<Line>,
}

impl Transaction {
    /// The fee rate in sat/vB, rounded down as hw rounds it
    pub fn fee_rate(&self) -> u64 {
        self.fee.checked_div(self.vsize).unwrap_or(0)
    }

    /// The address on the other side: who paid, or who was paid
    pub fn other_address(&self) -> Option<&str> {
        let lines = match self.direction {
            Direction::Incoming => &self.from,
            Direction::Outgoing => &self.to,
        };
        lines.first().map(|line| line.address.as_str())
    }

    /// Whether the balance counts it: a pending transaction only locks the
    /// coins it spends until the network has it
    pub fn counts(&self) -> bool {
        !self.status.is_pending()
    }
}

/// What locks a coin, if anything
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Lock {
    Free,
    /// `lockcoin`
    ByUser,
    ByTag(String),
    /// A pending transaction spends it, named by its short id
    ByPending(String),
}

#[derive(Clone, Debug)]
pub struct Coin {
    pub txid: String,
    pub index: u32,
    pub network: Network,
    pub amount: u64,
    pub address: String,
    pub path: String,
    pub confirmations: u32,
    pub tags: Vec<String>,
    pub lock: Lock,
}

impl Coin {
    /// A coin no lock holds, in a block or made by the wallet itself. An
    /// unconfirmed payment from others can still be replaced by its sender;
    /// a coin at a change address comes from a payment of the wallet.
    pub fn spendable(&self) -> bool {
        let change = self.path.split('/').nth(1) == Some("1");
        self.lock == Lock::Free && (self.confirmations > 0 || change)
    }
}

/// An address that `receive` gave out and nobody has paid yet
#[derive(Clone, Debug)]
pub struct Address {
    pub address: String,
    pub network: Network,
    pub kind: Kind,
    pub path: String,
    pub label: Option<String>,
    pub tags: Vec<String>,
}

#[derive(Clone, Debug)]
pub struct Portfolio {
    pub name: String,
    pub description: Option<String>,
    pub created: Time,
    pub networks: Vec<Network>,
    pub transactions: Vec<Transaction>,
    pub coins: Vec<Coin>,
    pub unused: Vec<Address>,
    pub synced: Time,
}

#[derive(Clone, Debug)]
pub struct Wallet {
    pub name: String,
    pub fingerprint: String,
    pub description: Option<String>,
    pub portfolios: Vec<Portfolio>,
}

/// What the GUI holds: the wallets, and the tags and contacts they share
#[derive(Clone, Debug)]
pub struct Data {
    pub wallets: Vec<Wallet>,
    pub tags: Vec<Tag>,
    pub contacts: Vec<Contact>,
    /// The time the prototype pretends it is
    pub now: Time,
}

/// The wallet and the portfolio in it, by index
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Active {
    pub wallet: usize,
    pub portfolio: usize,
}

impl Data {
    pub fn wallet(&self, active: Active) -> &Wallet {
        &self.wallets[active.wallet]
    }

    pub fn portfolio(&self, active: Active) -> &Portfolio {
        &self.wallet(active).portfolios[active.portfolio]
    }

    pub fn portfolio_mut(&mut self, active: Active) -> &mut Portfolio {
        &mut self.wallets[active.wallet].portfolios[active.portfolio]
    }

    pub fn tag(&self, name: &str) -> Option<&Tag> {
        self.tags.iter().find(|tag| tag.name == name)
    }

    pub fn contact_at(&self, address: &str) -> Option<&Contact> {
        self.contacts.iter().find(|c| c.address == address)
    }

    /// What a transaction is for, as a row names it: its label, else the
    /// contact it pays or that paid it, else the other address
    pub fn title_of(&self, tx: &Transaction) -> String {
        if let Some(label) = &tx.label {
            return label.clone();
        }
        let other = tx.other_address().unwrap_or_default();
        match self.contact_at(other) {
            Some(contact) => contact.name.clone(),
            None => crate::format::cut_address(other),
        }
    }

    /// The tags of a transaction and those of its contact, without repeats
    pub fn tags_of(&self, tx: &Transaction) -> Vec<String> {
        let mut tags = tx.tags.clone();
        let contact_tags = tx
            .other_address()
            .and_then(|address| self.contact_at(address))
            .map(|contact| contact.tags.clone())
            .unwrap_or_default();
        for tag in contact_tags {
            if !tags.contains(&tag) {
                tags.push(tag);
            }
        }
        tags
    }

    /// Contacts whose name or address starts a word with the text typed
    pub fn contacts_matching(&self, network: Network, typed: &str) -> Vec<&Contact> {
        let typed = typed.trim().to_lowercase();
        if typed.is_empty() {
            return Vec::new();
        }
        self.contacts
            .iter()
            .filter(|c| c.network == network)
            .filter(|c| {
                let name = c.name.to_lowercase();
                name.split_whitespace().any(|word| word.starts_with(&typed))
                    || c.address.to_lowercase().starts_with(&typed)
            })
            .collect()
    }
}

/// What a portfolio holds on a network
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Holdings {
    pub total: u64,
    pub spendable: u64,
    pub coins: usize,
}

impl Holdings {
    pub fn unspendable(self) -> u64 {
        self.total - self.spendable
    }
}

impl Portfolio {
    pub fn holdings(&self, network: Network) -> Holdings {
        self.coins
            .iter()
            .filter(|coin| coin.network == network)
            .fold(Holdings::default(), |h, coin| Holdings {
                total: h.total + coin.amount,
                spendable: h.spendable + if coin.spendable() { coin.amount } else { 0 },
                coins: h.coins + 1,
            })
    }

    /// The transactions, the newest first
    pub fn newest_first(&self) -> Vec<&Transaction> {
        let mut txs: Vec<&Transaction> = self.transactions.iter().collect();
        txs.sort_by(|a, b| b.time.cmp(&a.time));
        txs
    }

    pub fn transaction(&self, id: &str) -> Option<&Transaction> {
        self.transactions.iter().find(|tx| tx.id == id)
    }

    /// The balance on a network after each transaction that counts, oldest
    /// first, starting from nothing at the creation of the portfolio
    pub fn balance_history(&self, network: Network) -> Vec<(Time, u64)> {
        let mut txs: Vec<&Transaction> = self
            .transactions
            .iter()
            .filter(|tx| tx.network == network && tx.counts())
            .collect();
        txs.sort_by_key(|tx| tx.time);
        let mut balance: i64 = 0;
        let mut points = vec![(self.created, 0)];
        for tx in txs {
            balance += signed(tx);
            points.push((tx.time, balance.max(0) as u64));
        }
        points
    }

    /// The balance of the network after each transaction, by id
    pub fn balances_after(&self) -> BTreeMap<String, u64> {
        let mut map = BTreeMap::new();
        for network in Network::ALL {
            let mut txs: Vec<&Transaction> = self
                .transactions
                .iter()
                .filter(|tx| tx.network == network)
                .collect();
            txs.sort_by_key(|tx| tx.time);
            let mut balance: i64 = 0;
            for tx in txs {
                if tx.counts() {
                    balance += signed(tx);
                }
                map.insert(tx.id.clone(), balance.max(0) as u64);
            }
        }
        map
    }
}

fn signed(tx: &Transaction) -> i64 {
    match tx.direction {
        Direction::Incoming => tx.amount as i64,
        Direction::Outgoing => -(tx.amount as i64),
    }
}

/// A filter of the activity page
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Filter {
    All,
    Incoming,
    Outgoing,
    Pending,
    /// No tag on the transaction, nor on its contact (`txs --untagged`)
    Untagged,
    Tag(String),
}

impl Filter {
    pub fn keeps(&self, data: &Data, tx: &Transaction) -> bool {
        match self {
            Filter::All => true,
            Filter::Incoming => tx.direction == Direction::Incoming,
            Filter::Outgoing => tx.direction == Direction::Outgoing,
            Filter::Pending => tx.status.is_pending(),
            Filter::Untagged => data.tags_of(tx).is_empty(),
            Filter::Tag(tag) => data.tags_of(tx).contains(tag),
        }
    }
}

/// Whether a search matches a transaction: its label, contact, tags,
/// addresses or id hold every word typed, in any case
pub fn search_matches(data: &Data, tx: &Transaction, query: &str) -> bool {
    let mut haystack = vec![data.title_of(tx), tx.id.clone()];
    haystack.extend(data.tags_of(tx));
    haystack.extend(tx.to.iter().chain(&tx.from).map(|l| l.address.clone()));
    let haystack = haystack.join(" ").to_lowercase();
    query
        .split_whitespace()
        .all(|word| haystack.contains(&word.to_lowercase()))
}

/// Something that needs the user, as the overview lists it
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Attention {
    /// A pending transaction that waits for the mnemonic
    NotSigned(String),
    /// A pending transaction signed and not sent
    NotSent(String),
    /// How many transactions have no tag
    Untagged(usize),
    /// A network not synced for this many days
    NotSynced(Network, i64),
}

/// What needs the user in a portfolio, the most urgent first
pub fn attention(data: &Data, portfolio: &Portfolio) -> Vec<Attention> {
    let mut items = Vec::new();
    for tx in portfolio.newest_first() {
        match tx.status {
            Status::NotSigned => items.push(Attention::NotSigned(tx.id.clone())),
            Status::Signed => items.push(Attention::NotSent(tx.id.clone())),
            _ => {}
        }
    }
    let untagged = portfolio
        .transactions
        .iter()
        .filter(|tx| Filter::Untagged.keeps(data, tx))
        .count();
    if untagged > 0 {
        items.push(Attention::Untagged(untagged));
    }
    let days = data.now.day() - portfolio.synced.day();
    if days >= 2 {
        for &network in &portfolio.networks {
            items.push(Attention::NotSynced(network, days));
        }
    }
    items
}

/// The bits of each letter of a name, the high bit first: the logo of hw
/// draws "hw" this way, a row of eight squares for each letter.
pub fn name_bits(name: &str) -> Vec<[bool; 8]> {
    name.bytes()
        .map(|byte| std::array::from_fn(|i| byte & (0x80 >> i) != 0))
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_logo_spells_h_and_w_in_bits() {
        // h is 0x68 = 0110 1000, w is 0x77 = 0111 0111
        let (o, i) = (false, true);
        assert_eq!(
            name_bits("hw"),
            vec![[o, i, i, o, i, o, o, o], [o, i, i, i, o, i, i, i]]
        );
    }

    #[test]
    fn a_time_reads_back_its_calendar_date() {
        let time = Time::at(2026, 12, 21, 10, 42);
        assert_eq!(time.date(), (2026, 12, 21));
        assert_eq!(time.clock(), (10, 42, 0));
    }

    #[test]
    fn the_21st_of_december_2026_is_a_monday() {
        assert_eq!(Time::at(2026, 12, 21, 0, 0).weekday(), 0);
    }

    #[test]
    fn a_click_cycles_btc_then_bit_then_sat() {
        assert_eq!(Unit::Coin.next(), Unit::Bit);
        assert_eq!(Unit::Bit.next(), Unit::Sat);
        assert_eq!(Unit::Sat.next(), Unit::Coin);
    }
}
