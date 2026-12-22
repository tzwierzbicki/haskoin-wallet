//! The data the screens show, as plain types, and the pure rules that say
//! what a row names, which rows a filter keeps, and what needs the user.
//! Later, these types are decoded from the JSON answers of `hw`. The
//! figures derived from them (balances, months, periods) are in `figures`.

/// A network of a portfolio. The prototype has the two main ones; the
/// others appear only in Preferences.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Network {
    Btc,
    Bch,
}

impl Network {
    /// The networks a portfolio of the prototype can have
    pub const ALL: [Network; 2] = [Network::Btc, Network::Bch];

    /// The name of hw: btc, bch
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

    /// The name of the chain, as a title: Bitcoin, Bitcoin Cash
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
    /// The name of hw: bip44, bip84
    pub fn name(self) -> &'static str {
        match self {
            Kind::Bip44 => "bip44",
            Kind::Bip84 => "bip84",
        }
    }

    /// The kind of the account of a path, as bip84/0/3
    pub fn of_path(path: &str) -> Kind {
        if path.starts_with("bip84") {
            Kind::Bip84
        } else {
            Kind::Bip44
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
    /// The units of hw, in the order of the toggle of the status bar
    pub const ALL: [Unit; 3] = [Unit::Coin, Unit::Bit, Unit::Sat];

    /// The number of decimals of the unit
    pub fn places(self) -> usize {
        match self {
            Unit::Coin => 8,
            Unit::Bit => 2,
            Unit::Sat => 0,
        }
    }
}

/// A local wall-clock time, in seconds since 1 January 1970. The
/// prototype has no time zones: every time is on the clock of the computer.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub struct Time(pub i64);

impl Time {
    /// A time of a day, in UTC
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

    /// The start of the next day: the end of the day of this time
    pub fn end_of_day(self) -> Time {
        Time((self.day() + 1) * 86_400)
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

/// A calendar month, as a year and a month (1–12)
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub struct Month {
    pub year: i64,
    pub month: u32,
}

impl Month {
    /// The month of a time
    pub fn of(time: Time) -> Month {
        let (year, month, _) = time.date();
        Month { year, month }
    }

    /// The first moment of the month
    pub fn start(self) -> Time {
        Time::at(self.year, self.month, 1, 0, 0)
    }

    /// The month after
    pub fn next(self) -> Month {
        if self.month == 12 {
            Month {
                year: self.year + 1,
                month: 1,
            }
        } else {
            Month {
                month: self.month + 1,
                ..self
            }
        }
    }

    /// The month before
    pub fn previous(self) -> Month {
        if self.month == 1 {
            Month {
                year: self.year - 1,
                month: 12,
            }
        } else {
            Month {
                month: self.month - 1,
                ..self
            }
        }
    }
}

/// The colour of a tag, one of a palette that reads well in light and
/// dark styles (each has a class of `style.css`)
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Colour {
    Orange,
    Green,
    Purple,
    Blue,
    Pink,
    Brown,
}

impl Colour {
    /// The class of the small square before the name of a tag
    pub fn css_class(self) -> &'static str {
        match self {
            Colour::Orange => "tag-orange",
            Colour::Green => "tag-green",
            Colour::Purple => "tag-purple",
            Colour::Blue => "tag-blue",
            Colour::Pink => "tag-pink",
            Colour::Brown => "tag-brown",
        }
    }
}

#[derive(Clone, Debug)]
pub struct Tag {
    pub name: String,
    pub colour: Colour,
    /// A tag that locks the coins at its addresses, until `--unlock-coins`
    pub locks_coins: bool,
}

#[derive(Clone, Debug)]
pub struct Contact {
    pub name: String,
    pub address: String,
    pub network: Network,
    pub tags: Vec<String>,
}

/// What a transaction does to the portfolio. Internal moves funds between
/// two accounts of the portfolio; a payment to another portfolio is
/// outgoing here, and incoming there.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Direction {
    Incoming,
    Outgoing,
    Internal,
}

impl Direction {
    /// The word of hw: Incoming, Outgoing, Internal
    pub fn word(self) -> &'static str {
        match self {
            Direction::Incoming => "Incoming",
            Direction::Outgoing => "Outgoing",
            Direction::Internal => "Internal",
        }
    }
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
    /// Whether the transaction is not sent yet: not signed, or signed
    pub fn is_pending(self) -> bool {
        matches!(self, Status::NotSigned | Status::Signed)
    }

    /// The confirmations; none before the transaction is in a block
    pub fn confirmations(self) -> u32 {
        match self {
            Status::Confirmed(n) => n,
            _ => 0,
        }
    }

    /// Where the transaction is in the order of the chain, the newest
    /// first: pending, then waiting for a block, then in a block
    fn rank(self) -> u8 {
        match self {
            Status::NotSigned | Status::Signed => 0,
            Status::Unconfirmed => 1,
            Status::Confirmed(_) => 2,
        }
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
    /// What the portfolio gains or loses, the fee included. An internal
    /// transaction loses its fee alone.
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
            Direction::Outgoing | Direction::Internal => &self.to,
        };
        lines.first().map(|line| line.address.as_str())
    }

    /// Whether the balance counts it: a pending transaction only locks the
    /// coins it spends until the network has it
    pub fn counts(&self) -> bool {
        !self.status.is_pending()
    }

    /// What it adds to the balance, or takes from it
    pub fn signed_amount(&self) -> i64 {
        match self.direction {
            Direction::Incoming => self.amount as i64,
            Direction::Outgoing | Direction::Internal => -(self.amount as i64),
        }
    }

    /// The order of `hw txs`: pending first, then unconfirmed, then by
    /// block, the newest first
    pub fn chain_order(a: &Transaction, b: &Transaction) -> std::cmp::Ordering {
        a.status
            .rank()
            .cmp(&b.status.rank())
            .then(b.time.cmp(&a.time))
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
    pub lock: Lock,
}

/// What a coin can do now, in the words of `hw coins`
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CoinState {
    Spendable,
    LockedByTx,
    LockedByYou,
    LockedByTag,
    NotSpendableYet,
}

impl CoinState {
    /// The words of hw for the state of a coin
    pub fn words(self) -> &'static str {
        match self {
            CoinState::Spendable => "spendable",
            CoinState::LockedByTx => "locked by tx",
            CoinState::LockedByYou => "locked by you",
            CoinState::LockedByTag => "locked by tag",
            CoinState::NotSpendableYet => "not spendable yet",
        }
    }
}

impl Coin {
    /// A coin no lock holds is spendable once in a block, or at once when
    /// the wallet made it: an unconfirmed payment from others can still be
    /// replaced by its sender, while a coin at a change address comes from
    /// a payment of the wallet.
    pub fn state(&self) -> CoinState {
        let change = self.path.split('/').nth(1) == Some("1");
        match &self.lock {
            Lock::ByPending(_) => CoinState::LockedByTx,
            Lock::ByUser => CoinState::LockedByYou,
            Lock::ByTag(_) => CoinState::LockedByTag,
            Lock::Free if self.confirmations > 0 || change => CoinState::Spendable,
            Lock::Free => CoinState::NotSpendableYet,
        }
    }

    /// The coin as `lockcoin` names it: the short id of its transaction
    /// and the index of its output
    pub fn short_id(&self) -> String {
        format!("{}:{}", crate::format::short_id(&self.txid), self.index)
    }
}

/// An address the portfolio gave out, paid or not
#[derive(Clone, Debug)]
pub struct Address {
    pub address: String,
    pub network: Network,
    pub path: String,
    pub label: Option<String>,
    pub tags: Vec<String>,
}

impl Address {
    /// The kind of the account of the address, from its path
    pub fn kind(&self) -> Kind {
        Kind::of_path(&self.path)
    }

    /// A change address: the second chain of its account, as bip84/1/0
    pub fn is_change(&self) -> bool {
        self.path.split('/').nth(1) == Some("1")
    }
}

#[derive(Clone, Debug)]
pub struct Portfolio {
    pub name: String,
    pub description: Option<String>,
    pub created: Time,
    pub networks: Vec<Network>,
    pub transactions: Vec<Transaction>,
    pub coins: Vec<Coin>,
    pub addresses: Vec<Address>,
    pub synced: Time,
}

impl Portfolio {
    /// The transaction of a txid or a nosigHash
    pub fn transaction(&self, id: &str) -> Option<&Transaction> {
        self.transactions.iter().find(|tx| tx.id == id)
    }

    /// The transaction of a txid or a nosigHash, to change it
    pub fn transaction_mut(&mut self, id: &str) -> Option<&mut Transaction> {
        self.transactions.iter_mut().find(|tx| tx.id == id)
    }

    /// The transactions of a network in the order of `hw txs`
    pub fn ledger_order(&self, network: Network) -> Vec<&Transaction> {
        let mut txs: Vec<&Transaction> = self
            .transactions
            .iter()
            .filter(|tx| tx.network == network)
            .collect();
        txs.sort_by(|a, b| Transaction::chain_order(a, b));
        txs
    }

    /// An address of the portfolio
    pub fn address(&self, address: &str) -> Option<&Address> {
        self.addresses.iter().find(|a| a.address == address)
    }

    /// The accounts of the portfolio, as a network and a kind each
    pub fn accounts(&self) -> Vec<(Network, Kind)> {
        self.networks
            .iter()
            .flat_map(|&network| network.kinds().iter().map(move |&kind| (network, kind)))
            .collect()
    }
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
    /// The height of the tip of each network at the last sync
    pub tips: Vec<(Network, u32)>,
    /// The time the prototype pretends it is
    pub now: Time,
}

/// The wallet and the portfolio in it, by index
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Active {
    pub wallet: usize,
    pub portfolio: usize,
}

/// What a row says a transaction is for
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Description {
    /// A label, a contact, or the words hw uses for a transfer
    Words(String),
    /// The address on the other side, cut, when nothing names it
    Address(String),
}

impl Data {
    /// The wallet of a portfolio
    pub fn wallet(&self, active: Active) -> &Wallet {
        &self.wallets[active.wallet]
    }

    /// A portfolio of a wallet
    pub fn portfolio(&self, active: Active) -> &Portfolio {
        &self.wallet(active).portfolios[active.portfolio]
    }

    /// A portfolio of a wallet, to change it
    pub fn portfolio_mut(&mut self, active: Active) -> &mut Portfolio {
        &mut self.wallets[active.wallet].portfolios[active.portfolio]
    }

    /// The tag of a name
    pub fn tag(&self, name: &str) -> Option<&Tag> {
        self.tags.iter().find(|tag| tag.name == name)
    }

    /// The contact of an address of the address book
    pub fn contact_at(&self, address: &str) -> Option<&Contact> {
        self.contacts.iter().find(|c| c.address == address)
    }

    /// The height of the last block of a network
    pub fn tip(&self, network: Network) -> u32 {
        self.tips
            .iter()
            .find(|(n, _)| *n == network)
            .map_or(0, |(_, height)| *height)
    }

    /// The block of a confirmed transaction: one confirmation is the tip
    pub fn block_of(&self, tx: &Transaction) -> Option<u32> {
        match tx.status {
            Status::Confirmed(n) => Some(self.tip(tx.network) + 1 - n),
            _ => None,
        }
    }

    /// The portfolio of the wallet, other than `but`, that holds an address
    fn other_portfolio_at(&self, but: Active, address: &str) -> Option<&Portfolio> {
        self.wallet(but)
            .portfolios
            .iter()
            .enumerate()
            .find(|(i, p)| *i != but.portfolio && p.address(address).is_some())
            .map(|(_, p)| p)
    }

    /// What a transaction is for, as a row names it: its label, else the
    /// contact it pays or that paid it, else the words of hw for a
    /// transfer, else the other address
    pub fn describe(&self, active: Active, tx: &Transaction) -> Description {
        if let Some(label) = &tx.label {
            return Description::Words(label.clone());
        }
        let other = tx.other_address().unwrap_or_default();
        if let Some(contact) = self.contact_at(other) {
            return Description::Words(contact.name.clone());
        }
        if tx.direction == Direction::Internal {
            return Description::Words("Internal transfer".into());
        }
        if let Some(portfolio) = self.other_portfolio_at(active, other) {
            let way = match tx.direction {
                Direction::Incoming => "from",
                _ => "to",
            };
            return Description::Words(format!("Transfer {way} {}", portfolio.name));
        }
        Description::Address(crate::format::cut_address(other))
    }

    /// The description as plain text
    pub fn title_of(&self, active: Active, tx: &Transaction) -> String {
        match self.describe(active, tx) {
            Description::Words(text) | Description::Address(text) => text,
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

/// A filter of the ledger
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Filter {
    All,
    Incoming,
    Outgoing,
    Pending,
    /// No tag on the transaction, nor on its contact (`txs --untagged`)
    Untagged,
}

impl Filter {
    /// The filters, in the order of the filter bar
    pub const ALL: [Filter; 5] = [
        Filter::All,
        Filter::Incoming,
        Filter::Outgoing,
        Filter::Pending,
        Filter::Untagged,
    ];

    /// The label of the filter in the filter bar
    pub fn name(&self) -> &'static str {
        match self {
            Filter::All => "All",
            Filter::Incoming => "Incoming",
            Filter::Outgoing => "Outgoing",
            Filter::Pending => "Pending",
            Filter::Untagged => "Untagged",
        }
    }

    /// Whether the filter keeps a transaction
    pub fn keeps(&self, data: &Data, tx: &Transaction) -> bool {
        match self {
            Filter::All => true,
            Filter::Incoming => tx.direction == Direction::Incoming,
            Filter::Outgoing => tx.direction == Direction::Outgoing,
            Filter::Pending => tx.status.is_pending(),
            Filter::Untagged => data.tags_of(tx).is_empty(),
        }
    }
}

/// Whether a search matches a transaction: its description, tags,
/// addresses or id hold every word typed, in any case
pub fn search_matches(data: &Data, active: Active, tx: &Transaction, query: &str) -> bool {
    let mut haystack = vec![data.title_of(active, tx), tx.id.clone()];
    haystack.extend(tx.label.clone());
    haystack.extend(data.tags_of(tx));
    haystack.extend(tx.to.iter().chain(&tx.from).map(|l| l.address.clone()));
    let haystack = haystack.join(" ").to_lowercase();
    query
        .split_whitespace()
        .all(|word| haystack.contains(&word.to_lowercase()))
}

/// Something that needs the user, as the summary lists it
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Attention {
    /// A pending transaction that waits for the mnemonic
    NotSigned(String),
    /// A pending transaction signed and not sent
    NotSent(String),
    /// How many transactions of a network have no tag
    Untagged(Network, usize),
}

/// What needs the user in a portfolio: the pending transactions, the
/// newest first, then the transactions left to sort on each network
pub fn attention(data: &Data, portfolio: &Portfolio) -> Vec<Attention> {
    let mut items = Vec::new();
    for &network in &portfolio.networks {
        for tx in portfolio.ledger_order(network) {
            match tx.status {
                Status::NotSigned => items.push(Attention::NotSigned(tx.id.clone())),
                Status::Signed => items.push(Attention::NotSent(tx.id.clone())),
                _ => {}
            }
        }
    }
    for &network in &portfolio.networks {
        let untagged = portfolio
            .transactions
            .iter()
            .filter(|tx| tx.network == network && Filter::Untagged.keeps(data, tx))
            .count();
        if untagged > 0 {
            items.push(Attention::Untagged(network, untagged));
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
    fn the_month_after_december_is_january_of_the_next_year() {
        let december = Month {
            year: 2026,
            month: 12,
        };
        assert_eq!(
            december.next(),
            Month {
                year: 2027,
                month: 1
            }
        );
    }

    #[test]
    fn the_month_before_january_is_december_of_the_year_before() {
        let january = Month {
            year: 2027,
            month: 1,
        };
        assert_eq!(
            january.previous(),
            Month {
                year: 2026,
                month: 12
            }
        );
    }

    fn coin(path: &str, confirmations: u32, lock: Lock) -> Coin {
        Coin {
            txid: "e9be205d737e395af2f7ad06e5a9a2485bf394ffa490ebff9602fe25cda2df36".into(),
            index: 1,
            network: Network::Btc,
            amount: 50_000,
            address: "bc1qd205vvtzfkty6e6jsv0f3ul88mm6n7pm7kgjvc".into(),
            path: path.into(),
            confirmations,
            lock,
        }
    }

    #[test]
    fn an_unconfirmed_payment_from_others_is_not_spendable_yet() {
        let coin = coin("bip84/0/5", 0, Lock::Free);
        assert_eq!(coin.state(), CoinState::NotSpendableYet);
    }

    #[test]
    fn unconfirmed_change_of_the_wallet_is_spendable() {
        let coin = coin("bip84/1/3", 0, Lock::Free);
        assert_eq!(coin.state(), CoinState::Spendable);
    }

    #[test]
    fn a_coin_a_pending_transaction_spends_is_locked_by_tx() {
        let coin = coin("bip84/1/3", 12, Lock::ByPending("13442717".into()));
        assert_eq!(coin.state(), CoinState::LockedByTx);
    }

    #[test]
    fn a_coin_is_named_by_its_short_id_and_its_index() {
        assert_eq!(coin("bip84/1/3", 1, Lock::Free).short_id(), "e9be205d:1");
    }
}
