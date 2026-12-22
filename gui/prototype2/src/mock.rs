//! The invented data of the prototype: the wallets and portfolios of the
//! example of `hw portfolios` in the manual, and three months of payments
//! from September to December 2026, with addresses taken from the manual
//! and the tests. The client of `hw` takes the place of this module.

use crate::figures;
use crate::model::*;

/// The tips of the chains at `now`
const TIP_BTC: u32 = 975_310;
const TIP_BCH: u32 = 931_002;

/// The payment of the transfer from portfolio0 to portfolio1, a line of
/// both ledgers
const TRANSFER: &str = "5b391f3d9c1e49b31279c48b9cff2c4185f3ed5cc5455557693025d2846cf4af";

/// The txid that a payment of the prototype "sends" (`hw send`)
pub const SENT_TXID: &str = "8d9d52e56cbaafc4f2705852018b2211faae911f125be96282a693c663215a1a";

/// The nosigHash of a payment the prototype prepares
const NOSIG_HASH: &str = "f0ce68dc4e82845905a7c9ee8ae5d6c51d1451e21908a7e596689e8960e5e0b5";

// Others, on Bitcoin
const LANDLORD: &str = "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU";
const ALICE: &str = "bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4";
const BOB: &str = "bc1qhrdz0l0tzrcdeltuavsu8kn5tjj29m0m7wgdm4";
const EMPLOYER: &str = "1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ";
const GROCER: &str = "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo";
const EXCHANGE: &str = "bc1qj5e9ycrm73a38wen2t2a625amd4gek2f7v6xr6";
const POWER: &str = "1GAehh7TsJAHuUAeKZcXf5CnwuGuGgyX2S";
const BIKE_SHOP: &str = "1FvxFVrn5AQdyUUbZKVBKqHtD6cfaGNx5r";
const TICKETS: &str = "1NqNFsuS7K3dfF8RnAVr9YYCMvJuF9GCn6";
const MARKET: &str = "1LoVGDgRs9hTfTNJNuXKSpywcbdvwRXpmK";
const STRANGER: &str = "bc1qknv3fy496fhy5nrs95jch9d2rq5a5dwx8qmsf4";
const BOOKSHOP: &str = "bc1qrtmkfqwtavl80tm65mpwrrzt7pamm0syaageg2";
// Others, on Bitcoin Cash
const CAROL: &str = "bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a";
const ROASTER: &str = "bitcoincash:qp63uahgrxged4z5jswyt5dn5v3lzsem6cy4spdc2h";
const BUYER: &str = "bitcoincash:qp8sfdhgjlq68hlzka9lcsxtcnvuvnd0xqxugfzzc5";
const REGISTRAR: &str = "bitcoincash:qqyx49mu0kkn9ftfj6hje6g2wfer34yfnq5tahq3q6";
const RAILWAY: &str = "bitcoincash:qrauw9xxxlvgm4s6ye4swvmj4aw4c68fp579jhzlam";
const CAFE: &str = "bitcoincash:qryq64fz8ch3qcfk8twj57crv0pgt0ef353f374c3t";

/// An address of a portfolio, and its path
type Own = (&'static str, &'static str);

// portfolio0 on Bitcoin
const R0: Own = ("bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc", "bip84/0/0");
const R1: Own = ("bc1q2uprg958790vg0w8k5zjkntjh46mf3yc7vc782", "bip84/0/1");
const R2: Own = ("bc1q30arh9afqsymrypvya7lr68305lgv0cmfwr48w", "bip84/0/2");
const R3: Own = ("bc1q34aq5drpuwy3wgl9lhup9892qp6svr8ldzyy7c", "bip84/0/3");
const R4: Own = ("bc1q74rr85p6g48nxuzsh9cc6q0m4jqfuyg0wxjaar", "bip84/0/4");
const R5: Own = ("bc1q886qqrsms0ggsez6elckxfn4mpttyh3x9pgqqc", "bip84/0/5");
const R6: Own = ("bc1qetesxsjf99fje2q696gkl7xam5cv0lran49a8k", "bip84/0/6");
const R7: Own = ("bc1qf7vmha6hqljyhs405efn0hkwj98gz74v86kel2", "bip84/0/7");
const C0: Own = ("bc1q90u76d4knj3mgp3mc07lwryn0r9jaf73ytfzzp", "bip84/1/0");
const C1: Own = ("bc1qannfxke2tfd4l7vhepehpvt05y83v3qsf6nfkk", "bip84/1/1");
const C2: Own = ("bc1qcrfx4ynj3g2hxhft27pweevdak3600hy0d5dx3", "bip84/1/2");
const C3: Own = ("bc1qd205vvtzfkty6e6jsv0f3ul88mm6n7pm7kgjvc", "bip84/1/3");
const C4: Own = ("bc1ql5j70a05srlvee3ugweyqukdfwwaph4pwaup74", "bip84/1/4");
const L0: Own = ("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "bip44/0/0");
const L1: Own = ("1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg", "bip44/0/1");
const LC0: Own = ("17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn", "bip44/1/0");
// portfolio0 on Bitcoin Cash
const B0: Own = (
    "bitcoincash:qzvzk6v4gdxt705vcmt3nxwwl7j3pfzercknlz3k4u",
    "bip44/0/0",
);
const B1: Own = (
    "bitcoincash:qqj22md58nm09vpwsw82fyletkxkq36zxyxh322pru",
    "bip44/0/1",
);
const B2: Own = (
    "bitcoincash:qr08q88p9etk89wgv05nwlrkm4l0urz4cyl36hh9sv",
    "bip44/0/2",
);
const BC0: Own = (
    "bitcoincash:qp3wjpa3tjlj042z2wv7hahsldgwhwy0rq9sywjpyy",
    "bip44/1/0",
);
const BC1: Own = (
    "bitcoincash:qr95sy3j9xwd2ap32xkykttr4cvcu7as4y0qverfuy",
    "bip44/1/1",
);
// portfolio1 on Bitcoin
const S0: Own = ("bc1qm2l6zjex86aea8cepuhghwnk0sdly2lvzz23uf", "bip84/0/0");
const S1: Own = ("bc1qmtz9cyhf5zqaehgsd3apj2p9692zunjr89xa83", "bip84/0/1");
const S2: Own = ("bc1qnx0y3ap8f90px8ykvzt6vhzjpfcadnuvns3qpp", "bip84/0/2");
const S3: Own = ("bc1qq2tmmcngng78nllq2pvrkchcdukemtj56uyue0", "bip84/0/3");

/// The time the prototype runs at: 22 December 2026, 10:42
pub fn now() -> Time {
    Time::at(2026, 12, 22, 10, 42)
}

/// The wallets, tags and contacts the prototype shows
pub fn data() -> Data {
    Data {
        wallets: vec![
            Wallet {
                name: "wallet0".into(),
                fingerprint: "bc560f95".into(),
                description: Some("paper backup in the safe".into()),
                portfolios: vec![daily_spending(), savings()],
            },
            Wallet {
                name: "wallet1".into(),
                fingerprint: "4435aa1c".into(),
                description: None,
                portfolios: vec![empty_portfolio()],
            },
        ],
        tags: tags(),
        contacts: contacts(),
        tips: vec![(Network::Btc, TIP_BTC), (Network::Bch, TIP_BCH)],
        now: now(),
    }
}

fn tags() -> Vec<Tag> {
    let tag = |name: &str, colour, locks_coins| Tag {
        name: name.into(),
        colour,
        locks_coins,
    };
    vec![
        tag("rent", Colour::Orange, false),
        tag("salary", Colour::Green, false),
        tag("groceries", Colour::Blue, false),
        tag("utilities", Colour::Brown, false),
        tag("gifts", Colour::Pink, false),
        tag("kyc", Colour::Purple, true),
    ]
}

fn contacts() -> Vec<Contact> {
    let contact = |name: &str, address: &str, network, tags: &[&str]| Contact {
        name: name.into(),
        address: address.into(),
        network,
        tags: strings(tags),
    };
    vec![
        contact("Landlord", LANDLORD, Network::Btc, &["rent"]),
        contact("Northwind Studio", EMPLOYER, Network::Btc, &["salary"]),
        contact("Corner grocer", GROCER, Network::Btc, &["groceries"]),
        contact("Exchange account", EXCHANGE, Network::Btc, &["kyc"]),
        contact("Alice", ALICE, Network::Btc, &["gifts"]),
        contact("Bob", BOB, Network::Btc, &[]),
        contact("Carol", CAROL, Network::Bch, &["gifts"]),
    ]
}

fn strings(words: &[&str]) -> Vec<String> {
    words.iter().map(|w| w.to_string()).collect()
}

/// The payments of a portfolio on a network, written one by one
struct Ledger {
    network: Network,
    txs: Vec<Transaction>,
    /// Makes the invented txids of the ledger
    seed: u64,
}

impl Ledger {
    fn new(network: Network, seed: u64) -> Ledger {
        Ledger {
            network,
            txs: Vec::new(),
            seed,
        }
    }

    /// 64 hex digits that look like a txid, the same on each run
    fn next_txid(&mut self) -> String {
        (0..4)
            .map(|_| format!("{:016x}", splitmix(&mut self.seed)))
            .collect()
    }

    fn tip(&self) -> u32 {
        match self.network {
            Network::Btc => TIP_BTC,
            Network::Bch => TIP_BCH,
        }
    }

    /// The virtual size of a payment with one input and two outputs
    fn vsize(&self, path: &str) -> u64 {
        let size = figures::payment_size(self.network, 1);
        if Kind::of_path(path) == Kind::Bip84 {
            size
        } else {
            figures::payment_size(Network::Bch, 1)
        }
    }

    fn push(&mut self, tx: Transaction) -> &mut Transaction {
        self.txs.push(tx);
        self.txs.last_mut().expect("a transaction was written")
    }

    fn base(&mut self, time: Time, direction: Direction, kind: Kind) -> Transaction {
        Transaction {
            id: self.next_txid(),
            network: self.network,
            time,
            direction,
            amount: 0,
            fee: 0,
            vsize: 0,
            status: confirmed(time),
            label: None,
            tags: Vec::new(),
            kinds: vec![kind],
            lock_time: 0,
            to: Vec::new(),
            change: Vec::new(),
            from: Vec::new(),
        }
    }

    /// A payment from another wallet to an address of the portfolio
    fn receive(&mut self, time: Time, amount: u64, from: &str, at: Own) -> &mut Transaction {
        let vsize = self.vsize(at.1);
        let mut tx = self.base(time, Direction::Incoming, Kind::of_path(at.1));
        tx.amount = amount;
        tx.fee = vsize * 3;
        tx.vsize = vsize;
        tx.to = vec![own_line(at, amount)];
        tx.from = vec![other_line(from, amount + tx.fee)];
        self.push(tx)
    }

    /// A payment, from a coin rounded up to the next 0.005 coin, the rest
    /// back as change
    fn pay(
        &mut self,
        time: Time,
        amount: u64,
        to: &str,
        rate: u64,
        from: Own,
        change: Own,
    ) -> &mut Transaction {
        let vsize = self.vsize(from.1);
        let fee = vsize * rate;
        let input = (amount + fee).div_ceil(500_000) * 500_000;
        let lock_time = self.tip() - blocks_since(time);
        let mut tx = self.base(time, Direction::Outgoing, Kind::of_path(from.1));
        tx.amount = amount + fee;
        tx.fee = fee;
        tx.vsize = vsize;
        tx.lock_time = lock_time;
        tx.to = vec![other_line(to, amount)];
        tx.change = vec![own_line(change, input - amount - fee)];
        tx.from = vec![own_line(from, input)];
        self.push(tx)
    }

    /// A move of a whole coin between two accounts of the portfolio: it
    /// costs the fee alone
    fn transfer(
        &mut self,
        time: Time,
        input: u64,
        rate: u64,
        from: Own,
        to: Own,
    ) -> &mut Transaction {
        let vsize = self.vsize(from.1) - 31;
        let fee = vsize * rate;
        let mut tx = self.base(time, Direction::Internal, Kind::of_path(from.1));
        tx.kinds = vec![Kind::of_path(from.1), Kind::of_path(to.1)];
        tx.amount = fee;
        tx.fee = fee;
        tx.vsize = vsize;
        tx.to = vec![own_line(to, input - fee)];
        tx.from = vec![own_line(from, input)];
        self.push(tx)
    }
}

/// The steps of SplitMix64: numbers that look random, the same on each run
fn splitmix(state: &mut u64) -> u64 {
    *state = state.wrapping_add(0x9e37_79b9_7f4a_7c15);
    let mut z = *state;
    z = (z ^ (z >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
    z = (z ^ (z >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
    z ^ (z >> 31)
}

trait Describe {
    fn label(&mut self, label: &str) -> &mut Self;
    fn tag(&mut self, tag: &str) -> &mut Self;
    fn status(&mut self, status: Status) -> &mut Self;
}

impl Describe for Transaction {
    fn label(&mut self, label: &str) -> &mut Self {
        self.label = Some(label.into());
        self
    }

    fn tag(&mut self, tag: &str) -> &mut Self {
        self.tags.push(tag.into());
        self
    }

    fn status(&mut self, status: Status) -> &mut Self {
        self.status = status;
        self
    }
}

/// Ten minutes a block, from a time to now
fn blocks_since(time: Time) -> u32 {
    ((now().0 - time.0) / 600) as u32
}

fn confirmed(time: Time) -> Status {
    Status::Confirmed(blocks_since(time) + 1)
}

fn own_line(own: Own, amount: u64) -> Line {
    Line {
        address: own.0.into(),
        amount,
        path: Some(own.1.into()),
    }
}

fn other_line(address: &str, amount: u64) -> Line {
    Line {
        address: address.into(),
        amount,
        path: None,
    }
}

fn day(month: u32, day: u32, hour: u32, minute: u32) -> Time {
    Time::at(2026, month, day, hour, minute)
}

#[rustfmt::skip]
fn daily_spending_btc() -> Vec<Transaction> {
    let mut l = Ledger::new(Network::Btc, 0x6877_0001);
    l.receive(day(9, 24, 9, 12), 2_000_000, EXCHANGE, R0);
    l.pay(day(9, 26, 13, 5), 31_500, GROCER, 5, R0, C0);
    l.pay(day(9, 28, 18, 20), 80_000, TICKETS, 8, C0, C1).label("concert tickets");
    l.receive(day(9, 30, 18, 3), 1_500_000, EMPLOYER, R1).label("salary of September");
    l.pay(day(10, 1, 8, 30), 600_000, LANDLORD, 20, L0, LC0).label("rent of October").tag("rent");
    l.pay(day(10, 3, 12, 15), 45_000, GROCER, 10, C1, C0);
    l.pay(day(10, 7, 19, 40), 120_000, ALICE, 8, C0, C1).label("birthday of Alice");
    l.pay(day(10, 11, 10, 5), 38_500, MARKET, 6, C1, C0).label("farmers market").tag("groceries");
    l.transfer(day(10, 14, 16, 30), 400_000, 5, LC0, R2);
    l.receive(day(10, 19, 20, 22), 75_000, BOB, R2);
    l.pay(day(10, 25, 14, 0), 210_000, BIKE_SHOP, 16, R1, C1).label("new bike lights");
    l.receive(day(10, 31, 18, 0), 1_500_000, EMPLOYER, R2).label("salary of October");
    l.pay(day(11, 1, 8, 45), 600_000, LANDLORD, 12, L1, LC0).label("rent of November").tag("rent");
    l.pay(day(11, 4, 9, 30), 89_000, POWER, 6, C0, C2).label("electricity of October").tag("utilities");
    l.pay(day(11, 6, 11, 30), 52_300, GROCER, 5, C2, C0);
    l.pay(day(11, 13, 17, 45), 85_000, BOOKSHOP, 10, C0, C2);
    l.pay(day(11, 16, 10, 0), 500_000, S2.0, 6, R2, C0).label("to savings").id = TRANSFER.into();
    l.receive(day(11, 20, 9, 10), 1_000_000, EXCHANGE, R3);
    l.pay(day(11, 22, 16, 20), 41_200, GROCER, 4, C0, C2);
    l.receive(day(11, 30, 18, 0), 1_500_000, EMPLOYER, R4).label("salary of November");
    l.pay(day(12, 1, 8, 30), 600_000, LANDLORD, 15, R2, C1).label("rent of December").tag("rent");
    l.pay(day(12, 3, 9, 40), 92_000, POWER, 6, C2, C0).label("electricity of November").tag("utilities");
    l.pay(day(12, 5, 13, 0), 61_750, GROCER, 5, C1, C0);
    l.pay(day(12, 9, 19, 45), 150_000, TICKETS, 8, C0, C2);
    l.receive(day(12, 12, 10, 30), 30_000, STRANGER, L1);
    l.pay(day(12, 15, 11, 0), 250_000, ALICE, 10, R1, C1).label("Christmas present for Alice");
    l.pay(day(12, 18, 12, 10), 47_900, GROCER, 6, C1, C2);
    // Signed on the offline computer, not sent yet
    l.pay(day(12, 19, 15, 30), 95_000, BIKE_SHOP, 6, C2, C3).label("bike repair").status(Status::Signed);
    l.receive(day(12, 21, 21, 15), 120_000, BOB, R5).label("Bob pays back the concert").status(Status::Unconfirmed);
    l.pay(day(12, 22, 9, 58), 38_400, GROCER, 4, C0, C3).status(Status::Unconfirmed);
    // The payment of the manual, prepared and waiting for the mnemonic
    l.pay(day(12, 22, 10, 20), 600_000, LANDLORD, 10, R4, C4).label("rent of January").tag("rent").status(Status::NotSigned);
    l.txs
}

#[rustfmt::skip]
fn daily_spending_bch() -> Vec<Transaction> {
    let mut l = Ledger::new(Network::Bch, 0x6877_0002);
    l.receive(day(10, 2, 19, 40), 5_000_000, CAROL, B0).label("my share of the trip");
    l.pay(day(10, 15, 8, 20), 420_000, ROASTER, 1, B0, BC0).label("coffee beans");
    l.receive(day(10, 28, 17, 5), 1_200_000, BUYER, B1).label("sold the old monitor");
    l.pay(day(11, 9, 12, 0), 350_000, REGISTRAR, 1, BC0, BC1).label("domain name renewal").tag("utilities");
    l.pay(day(11, 28, 20, 5), 1_200_000, CAROL, 1, B1, BC0).label("dinner with Carol");
    l.pay(day(12, 6, 15, 45), 180_000, CAFE, 1, BC0, BC1);
    l.receive(day(12, 14, 11, 20), 250_000, CAROL, B1).label("Carol pays her half");
    l.pay(day(12, 19, 7, 50), 640_000, RAILWAY, 2, BC1, BC0).label("train tickets");
    l.txs
}

fn daily_spending() -> Portfolio {
    let mut transactions = daily_spending_btc();
    transactions.extend(daily_spending_bch());
    let coins = vec![
        coin(&transactions, "20 Nov", R3, Lock::ByTag("kyc".into())),
        coin(
            &transactions,
            "30 Nov",
            R4,
            Lock::ByPending("rent of January".into()),
        ),
        coin(&transactions, "21 Dec", R5, Lock::Free),
        coin(&transactions, "12 Dec", L1, Lock::ByUser),
        coin(
            &transactions,
            "18 Dec",
            C2,
            Lock::ByPending("bike repair".into()),
        ),
        coin(&transactions, "15 Dec", C1, Lock::Free),
        coin(&transactions, "3 Dec", C0, Lock::Free),
        coin(&transactions, "22 Dec", C3, Lock::Free),
        coin(&transactions, "14 Dec", B1, Lock::Free),
        coin(&transactions, "19 Dec", BC0, Lock::Free),
    ];
    let mut portfolio = Portfolio {
        name: "portfolio0".into(),
        description: Some("daily spending".into()),
        created: day(9, 22, 20, 0),
        networks: vec![Network::Btc, Network::Bch],
        transactions,
        coins,
        addresses: daily_spending_addresses(),
        synced: day(12, 22, 10, 40),
    };
    name_pending_locks(&mut portfolio);
    settle_last_coins(&mut portfolio);
    portfolio
}

#[rustfmt::skip]
fn daily_spending_addresses() -> Vec<Address> {
    let btc = Network::Btc;
    vec![
        address(R0, btc, Some("exchange withdrawals"), &["kyc"]),
        address(R1, btc, Some("salary"), &["salary"]),
        address(R2, btc, None, &[]),
        address(R3, btc, Some("exchange, November"), &["kyc"]),
        address(R4, btc, Some("salary"), &["salary"]),
        address(R5, btc, Some("for Bob"), &[]),
        address(R6, btc, None, &[]),
        address(R7, btc, Some("for the exchange"), &["kyc"]),
        address(C0, btc, None, &[]),
        address(C1, btc, None, &[]),
        address(C2, btc, None, &[]),
        address(C3, btc, None, &[]),
        address(L0, btc, Some("old wallet"), &[]),
        address(L1, btc, Some("tips"), &[]),
        address(LC0, btc, None, &[]),
        address(B0, Network::Bch, Some("trip with Carol"), &["gifts"]),
        address(B1, Network::Bch, None, &[]),
        address(B2, Network::Bch, None, &[]),
        address(BC0, Network::Bch, None, &[]),
    ]
}

fn address(own: Own, network: Network, label: Option<&str>, tags: &[&str]) -> Address {
    Address {
        address: own.0.into(),
        network,
        path: own.1.into(),
        label: label.map(Into::into),
        tags: strings(tags),
    }
}

/// A coin paid to an address by the transaction of a day, as 20 Nov
fn coin(txs: &[Transaction], on: &str, at: Own, lock: Lock) -> Coin {
    let (tx, index, line) = txs
        .iter()
        .filter(|tx| crate::format::day(tx.time) == on)
        .find_map(|tx| {
            let lines = tx.to.iter().chain(&tx.change);
            let (index, line) = lines.enumerate().find(|(_, l)| l.address == at.0)?;
            Some((tx, index, line))
        })
        .expect("a coin of a transaction of the mock");
    Coin {
        txid: tx.id.clone(),
        index: index as u32,
        network: tx.network,
        amount: line.amount,
        address: at.0.into(),
        path: at.1.into(),
        confirmations: tx.status.confirmations(),
        lock,
    }
}

/// A coin of the mock names the pending transaction that spends it by
/// its label; hw names it by its short id
fn name_pending_locks(portfolio: &mut Portfolio) {
    for coin in &mut portfolio.coins {
        if let Lock::ByPending(label) = &coin.lock {
            let tx = portfolio
                .transactions
                .iter()
                .find(|tx| tx.label.as_deref() == Some(label.as_str()))
                .expect("a pending transaction of the mock");
            coin.lock = Lock::ByPending(crate::format::short_id(&tx.id).into());
        }
    }
}

/// The invented payments do not spend their coins one by one, so the last
/// coin of each network takes what makes the coins add up to the balance
/// that the transactions give
fn settle_last_coins(portfolio: &mut Portfolio) {
    for network in Network::ALL {
        let balance = figures::ledger(portfolio, network)
            .iter()
            .find_map(|entry| entry.balance)
            .unwrap_or(0);
        let others: u64 = portfolio
            .coins
            .iter()
            .filter(|c| c.network == network)
            .map(|c| c.amount)
            .sum();
        if let Some(last) = portfolio
            .coins
            .iter_mut()
            .rev()
            .find(|c| c.network == network)
        {
            last.amount = (balance + last.amount)
                .checked_sub(others)
                .expect("the other coins of the mock hold less than the balance");
        }
    }
}

#[rustfmt::skip]
fn savings() -> Portfolio {
    let mut l = Ledger::new(Network::Btc, 0x6877_0003);
    l.receive(day(10, 10, 11, 0), 25_000_000, EXCHANGE, S0).label("the bonus of the year");
    l.receive(day(11, 16, 10, 0), 500_000, R2.0, S2).id = TRANSFER.into();
    l.receive(day(12, 2, 9, 30), 3_000_000, EXCHANGE, S1).label("monthly saving");
    let transactions = l.txs;
    let coins = vec![
        coin(&transactions, "10 Oct", S0, Lock::ByTag("kyc".into())),
        coin(&transactions, "16 Nov", S2, Lock::Free),
        coin(&transactions, "2 Dec", S1, Lock::ByTag("kyc".into())),
    ];
    let btc = Network::Btc;
    Portfolio {
        name: "portfolio1".into(),
        description: Some("savings".into()),
        created: day(9, 22, 20, 5),
        networks: vec![btc],
        transactions,
        coins,
        addresses: vec![
            address(S0, btc, Some("bonus"), &["kyc"]),
            address(S1, btc, Some("monthly saving"), &["kyc"]),
            address(S2, btc, Some("from daily spending"), &[]),
            address(S3, btc, None, &[]),
        ],
        synced: day(12, 17, 8, 15),
    }
}

fn empty_portfolio() -> Portfolio {
    Portfolio {
        name: "portfolio0".into(),
        description: None,
        created: day(11, 12, 14, 30),
        networks: Vec::new(),
        transactions: Vec::new(),
        coins: Vec::new(),
        addresses: Vec::new(),
        synced: day(12, 22, 10, 40),
    }
}

/// The fee rates of recent blocks, as `hw fees` gives them: low, median
/// and high, in sat/vB
pub fn fee_rates(network: Network) -> [u64; 3] {
    match network {
        Network::Btc => [2, 6, 14],
        Network::Bch => [1, 1, 2],
    }
}

/// A transaction a payment builds, as `hw send` shows it before the
/// mnemonic: prepared, not signed, with its nosigHash
pub fn prepared(
    network: Network,
    to: &[(String, u64)],
    rate: u64,
    label: Option<String>,
    tags: Vec<String>,
) -> Transaction {
    let (from, change) = match network {
        Network::Btc => (C1, C4),
        Network::Bch => (BC0, BC1),
    };
    let vsize = figures::payment_size(network, to.len());
    let fee = vsize * rate;
    let paid: u64 = to.iter().map(|(_, amount)| amount).sum();
    let input = (paid + fee).div_ceil(500_000) * 500_000;
    let tip = if network == Network::Btc {
        TIP_BTC
    } else {
        TIP_BCH
    };
    Transaction {
        id: NOSIG_HASH.into(),
        network,
        time: now(),
        direction: Direction::Outgoing,
        amount: paid + fee,
        fee,
        vsize,
        status: Status::NotSigned,
        label,
        tags,
        kinds: vec![Kind::of_path(from.1)],
        lock_time: tip,
        to: to
            .iter()
            .map(|(address, amount)| other_line(address, *amount))
            .collect(),
        change: vec![own_line(change, input - paid - fee)],
        from: vec![own_line(from, input)],
    }
}

/// The transaction once sent: its txid in place of the nosigHash
pub fn sent(mut tx: Transaction) -> Transaction {
    tx.id = SENT_TXID.into();
    tx.status = Status::Unconfirmed;
    tx
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_coins_of_each_network_add_up_to_the_balance_of_its_ledger() {
        let portfolio = daily_spending();
        for network in Network::ALL {
            let ledger = figures::ledger(&portfolio, network);
            let newest = ledger.iter().find_map(|entry| entry.balance);
            let coins = figures::balance(&portfolio, network).total;
            assert_eq!(Some(coins), newest, "on {}", network.name());
        }
    }

    #[test]
    fn the_transfer_between_portfolios_is_a_line_of_both_ledgers() {
        let data = data();
        let [daily, savings] = &data.wallets[0].portfolios[..] else {
            panic!("wallet0 has two portfolios");
        };
        let sent = daily.transaction(TRANSFER).map(|tx| tx.direction);
        let received = savings.transaction(TRANSFER).map(|tx| tx.direction);
        assert_eq!(sent, Some(Direction::Outgoing));
        assert_eq!(received, Some(Direction::Incoming));
    }
}
