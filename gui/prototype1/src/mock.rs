//! The invented data of the prototype: the wallets and portfolios of the
//! example of `hw portfolios` in the manual, three months of payments, and
//! addresses and txids taken from the manual and the tests. The client of
//! `hw` takes the place of this module.

use crate::model::*;

/// The tip of the chain at `now`, from the examples of `hw sync`
const TIP: u32 = 975_310;

/// The pending payment of the rent, waiting for the mnemonic
pub const PENDING_RENT: &str = "13442717d493c0bfa3d32b943e074bfdeabe3b613660381b082fd52586a2900e";

/// The nosigHash of the payment of the manual (`hw send`), which the send
/// flow prepares
const NOSIG_HASH: &str = "f0ce68dc4e82845905a7c9ee8ae5d6c51d1451e21908a7e596689e8960e5e0b5";

/// The txid that the send flow of the prototype "sends" (`hw send`)
pub const SENT_TXID: &str = "8d9d52e56cbaafc4f2705852018b2211faae911f125be96282a693c663215a1a";

const LANDLORD: &str = "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU";
const ALICE: &str = "bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4";
const BOB: &str = "bc1qhrdz0l0tzrcdeltuavsu8kn5tjj29m0m7wgdm4";
const EMPLOYER: &str = "1PxH6Yutj49mRAabGvcTxnLkFZCuXDXvRJ";
const GROCER: &str = "17Hc4H2HwzLfgmr7zYqrhXQPGpNEvK2NUo";
const MARKET: &str = "1LoVGDgRs9hTfTNJNuXKSpywcbdvwRXpmK";
const EXCHANGE: &str = "bc1qj5e9ycrm73a38wen2t2a625amd4gek2f7v6xr6";
const CAROL: &str = "bitcoincash:qpm2qsznhks23z7629mms6s4cwef74vcwvy22gdx6a";

pub fn now() -> Time {
    Time::at(2026, 12, 21, 10, 42)
}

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
        now: now(),
    }
}

fn tags() -> Vec<Tag> {
    let tag = |name: &str, colour, locks_coins, addresses| Tag {
        name: name.into(),
        colour,
        locks_coins,
        addresses,
    };
    vec![
        tag("rent", Colour::Orange, false, 0),
        tag("salary", Colour::Green, false, 2),
        tag("kyc", Colour::Purple, true, 2),
        tag("groceries", Colour::Teal, false, 0),
        tag("gifts", Colour::Pink, false, 1),
    ]
}

fn contacts() -> Vec<Contact> {
    let contact = |name: &str, address: &str, network, tags: &[&str]| Contact {
        name: name.into(),
        address: address.into(),
        network,
        tags: tags.iter().map(|t| t.to_string()).collect(),
    };
    vec![
        contact("Landlord", LANDLORD, Network::Btc, &["rent"]),
        contact("Alice", ALICE, Network::Btc, &["gifts"]),
        contact("Bob", BOB, Network::Btc, &[]),
        contact("Northwind Studio", EMPLOYER, Network::Btc, &["salary"]),
        contact("Corner grocer", GROCER, Network::Btc, &["groceries"]),
        contact("Farmers market", MARKET, Network::Btc, &["groceries"]),
        contact("Exchange account", EXCHANGE, Network::Btc, &["kyc"]),
        contact("Carol", CAROL, Network::Bch, &["gifts"]),
    ]
}

/// The payments of a portfolio on a network, written one by one
struct Ledger {
    network: Network,
    txs: Vec<Transaction>,
}

/// Where a payment comes from or goes to, in the portfolio: an address and
/// its path
type Own<'a> = (&'a str, &'a str);

impl Ledger {
    fn new(network: Network) -> Ledger {
        Ledger {
            network,
            txs: Vec::new(),
        }
    }

    /// The virtual size of a payment with one input and two outputs
    fn vsize(&self, path: &str) -> u64 {
        if path.starts_with("bip84") { 141 } else { 226 }
    }

    fn receive(
        &mut self,
        id: &str,
        time: Time,
        amount: u64,
        from: &str,
        at: Own,
        label: Option<&str>,
    ) {
        let vsize = self.vsize(at.1);
        let fee = vsize * 3;
        self.txs.push(Transaction {
            id: id.into(),
            network: self.network,
            time,
            direction: Direction::Incoming,
            amount,
            fee,
            vsize,
            status: confirmed(time),
            label: label.map(Into::into),
            tags: Vec::new(),
            kinds: vec![kind_of(at.1)],
            lock_time: 0,
            to: vec![own_line(at, amount)],
            change: Vec::new(),
            from: vec![Line {
                address: from.into(),
                amount: amount + fee,
                path: None,
            }],
        });
    }

    /// A payment, from a coin rounded up to the next 0.005 coin, the rest
    /// back as change
    #[allow(clippy::too_many_arguments)]
    fn pay(
        &mut self,
        id: &str,
        time: Time,
        amount: u64,
        to: &str,
        rate: u64,
        from: Own,
        change: Own,
        label: Option<&str>,
    ) {
        let vsize = self.vsize(from.1);
        let fee = vsize * rate;
        let input = (amount + fee).div_ceil(500_000) * 500_000;
        let status = confirmed(time);
        self.txs.push(Transaction {
            id: id.into(),
            network: self.network,
            time,
            direction: Direction::Outgoing,
            amount: amount + fee,
            fee,
            vsize,
            status,
            label: label.map(Into::into),
            tags: Vec::new(),
            kinds: vec![kind_of(from.1)],
            lock_time: height_at(time),
            to: vec![Line {
                address: to.into(),
                amount,
                path: None,
            }],
            change: vec![own_line(change, input - amount - fee)],
            from: vec![own_line(from, input)],
        });
    }

    /// Change the last transaction written
    fn last(&mut self) -> &mut Transaction {
        self.txs.last_mut().expect("a transaction was written")
    }

    fn tagged(&mut self, tags: &[&str]) {
        self.last().tags = tags.iter().map(|t| t.to_string()).collect();
    }
}

fn confirmed(time: Time) -> Status {
    let blocks = ((now().0 - time.0) / 600) as u32;
    Status::Confirmed(blocks + 1)
}

/// The height of the chain at a time, for the lock time against fee sniping
fn height_at(time: Time) -> u32 {
    TIP - ((now().0 - time.0) / 600) as u32
}

fn kind_of(path: &str) -> Kind {
    if path.starts_with("bip84") {
        Kind::Bip84
    } else {
        Kind::Bip44
    }
}

fn own_line(own: Own, amount: u64) -> Line {
    Line {
        address: own.0.into(),
        amount,
        path: Some(own.1.into()),
    }
}

fn day(month: u32, day: u32, hour: u32, minute: u32) -> Time {
    Time::at(2026, month, day, hour, minute)
}

// The addresses of portfolio0 on btc, with their paths
const R0: Own = ("bc1qynnywxcvs9dwuqk8h53xzn9kpeyprgqeacxwtc", "bip84/0/0");
const R1: Own = ("bc1q2uprg958790vg0w8k5zjkntjh46mf3yc7vc782", "bip84/0/1");
const R2: Own = ("bc1q30arh9afqsymrypvya7lr68305lgv0cmfwr48w", "bip84/0/2");
const R3: Own = ("bc1q34aq5drpuwy3wgl9lhup9892qp6svr8ldzyy7c", "bip84/0/3");
const R4: Own = ("bc1q74rr85p6g48nxuzsh9cc6q0m4jqfuyg0wxjaar", "bip84/0/4");
const R5: Own = ("bc1q886qqrsms0ggsez6elckxfn4mpttyh3x9pgqqc", "bip84/0/5");
const C0: Own = ("bc1q90u76d4knj3mgp3mc07lwryn0r9jaf73ytfzzp", "bip84/1/0");
const C1: Own = ("bc1qannfxke2tfd4l7vhepehpvt05y83v3qsf6nfkk", "bip84/1/1");
const C2: Own = ("bc1qcrfx4ynj3g2hxhft27pweevdak3600hy0d5dx3", "bip84/1/2");
const C3: Own = ("bc1qd205vvtzfkty6e6jsv0f3ul88mm6n7pm7kgjvc", "bip84/1/3");
const L0: Own = ("1KEn7jEXa7KCLeZy59dka5qRJBLnPMmrLj", "bip44/0/0");
const L1: Own = ("1AVj9WSYayTwUd8rS1mTTo4A6CPsS83VTg", "bip44/0/1");
const LC0: Own = ("17KiDLpE3r92gWR8kFGkYDtgHqEVJrznvn", "bip44/1/0");

#[rustfmt::skip]
fn daily_spending() -> Portfolio {
    let mut btc = Ledger::new(Network::Btc);
    btc.receive("3b273748d0c04a80d77cc5530af411b3b907480b5d25f1146ae684dd9ef753ab", day(9, 24, 9, 12), 2_000_000, EXCHANGE, R0, None);
    btc.receive("747fbb653f5e226ed66c8b59d2d60c90c342dd6b641bd64f4a02b553c8303964", day(9, 30, 18, 3), 1_500_000, EMPLOYER, R1, Some("salary of September"));
    btc.pay("0c5868e956b65769013d8ba96d35e6ecc6f100111fc8ef74956eb730d262d659", day(10, 1, 8, 30), 600_000, LANDLORD, 20, L0, LC0, Some("rent of October"));
    btc.tagged(&["rent"]);
    btc.pay("241f0958481c6758715bb1dae1c488199af406b239cb3839c5767a94f0fef691", day(10, 4, 12, 15), 45_000, GROCER, 10, R0, C0, None);
    btc.pay("3167643163f54a3211e9f783a63f2c65111d3773ae16a919e3a089f080d4f239", day(10, 11, 17, 40), 120_000, ALICE, 8, C0, C1, Some("birthday of Alice"));
    btc.pay("356fc7775112bc59cf6a97928b939b1398bfa20aa9a32dad305812f731a73e37", day(10, 15, 10, 5), 38_500, MARKET, 6, C1, C0, None);
    btc.receive("571128fdb6561a2068243db110f4e335df5166fe57cf760d7bb642e1a44ef878", day(10, 19, 20, 22), 75_000, BOB, R2, None);
    btc.pay("5b391f3d9c1e49b31279c48b9cff2c4185f3ed5cc5455557693025d2846cf4af", day(10, 25, 14, 0), 210_000, "1FvxFVrn5AQdyUUbZKVBKqHtD6cfaGNx5r", 16, R1, C1, None);
    btc.receive("5dfcc57e972afa9d2a5bd425c3a035e7d24c15ab2b15c5d55b5c4f8701a5b23a", day(10, 31, 18, 0), 1_500_000, EMPLOYER, R2, Some("salary of October"));
    btc.pay("60026705acb71177fae2252986cdbfad564942e2373c4944f20759a1df54f9d7", day(11, 1, 8, 45), 600_000, LANDLORD, 12, L1, LC0, Some("rent of November"));
    btc.tagged(&["rent"]);
    btc.pay("60d5fa22cea9fbcd0e78c8fca744b004e55c29a13e58306ca0fb7f0878f9b69d", day(11, 6, 11, 30), 52_300, GROCER, 5, C0, C2, None);
    btc.pay("6397211649251b98a4c588c59dd95b425a805feabb32da028bfca0d125c8f0d4", day(11, 13, 17, 45), 85_000, "1NqNFsuS7K3dfF8RnAVr9YYCMvJuF9GCn6", 10, C2, C0, Some("concert tickets"));
    btc.receive("648d8999f693693f093da3fa56c6718f6cbd863cf848ddc369bb1d32d7fd87aa", day(11, 20, 9, 10), 1_000_000, EXCHANGE, R3, None);
    btc.pay("89c70fb28c9c6d302c3c623e1050e0e1e357686c4101d905f65772d2f274db14", day(11, 22, 16, 20), 41_200, MARKET, 4, C0, C2, None);
    btc.receive("a16ab47fec4dadea83515835516e9240df6507475dd0f0c8cd4eba835cfd080e", day(11, 30, 18, 0), 1_500_000, EMPLOYER, R4, Some("salary of November"));
    btc.pay("a2cd3280638ce0b9dd7b2470ac91a45c24841f191da20bf4059e8254d79a61a5", day(12, 1, 8, 30), 600_000, LANDLORD, 15, R0, C1, Some("rent of December"));
    btc.tagged(&["rent"]);
    btc.pay("ab6c4eff375442b68eab368ceeed561b04b7d6e309564b8cf95cd584565f7388", day(12, 5, 13, 0), 61_750, GROCER, 5, C1, C0, None);
    btc.pay("b6ddfd44eacd18390edf77f67492098e3484bdbeee69a6b85700606ee1add35b", day(12, 9, 19, 45), 150_000, "1GAehh7TsJAHuUAeKZcXf5CnwuGuGgyX2S", 8, C0, C2, None);
    btc.receive("cb585cb95038fcbc1323b1133f2f4a934c601de030eaa98987172bb402794b1c", day(12, 12, 10, 30), 30_000, "bc1qknv3fy496fhy5nrs95jch9d2rq5a5dwx8qmsf4", L1, None);
    btc.pay("cdde9e9d9d163f3dbb6f644c5231915dff702a7445cbb6b184ab8de435ff2f36", day(12, 15, 11, 0), 250_000, ALICE, 10, R1, C1, Some("Christmas present for Alice"));
    btc.pay("da6b05b2ecdd822700a84064fbb0e7f64fb071c068a21b3ed6d8b2fc170c0c39", day(12, 18, 12, 10), 47_900, MARKET, 6, C1, C2, None);
    btc.receive("e0a970a1ad60c17f3df6a588e3fc7ebd41505b57fe79b0b7e620474c568f4451", day(12, 20, 21, 15), 120_000, BOB, R5, Some("Bob pays back the concert"));
    btc.last().status = Status::Unconfirmed;
    btc.pay("e9be205d737e395af2f7ad06e5a9a2485bf394ffa490ebff9602fe25cda2df36", day(12, 21, 9, 58), 38_400, GROCER, 4, C0, C3, None);
    btc.last().status = Status::Unconfirmed;
    // Signed on the offline computer, not sent yet
    btc.pay("0582f7d7ed5535f468dc87a96dadcde759e9eace6a9e40f61fa3f2a723024f1e", day(12, 19, 15, 30), 95_000, "1FvxFVrn5AQdyUUbZKVBKqHtD6cfaGNx5r", 6, C2, C3, Some("bike repair"));
    btc.last().status = Status::Signed;
    // The payment of the manual, prepared and waiting for the mnemonic
    btc.pay(PENDING_RENT, day(12, 21, 10, 20), 600_000, LANDLORD, 10, R4, LC0, Some("rent of January"));
    btc.last().status = Status::NotSigned;
    btc.tagged(&["rent"]);

    let mut bch = Ledger::new(Network::Bch);
    let own_bch: Own = ("bitcoincash:qzvzk6v4gdxt705vcmt3nxwwl7j3pfzercknlz3k4u", "bip44/0/0");
    let change_bch: Own = ("bitcoincash:qp3wjpa3tjlj042z2wv7hahsldgwhwy0rq9sywjpyy", "bip44/1/0");
    bch.receive("08d847645a7389f60bc35545b6b54aef449620dbc139433df4fbc874f6c53567", day(10, 2, 19, 40), 5_000_000, CAROL, own_bch, Some("my share of the trip"));
    bch.pay("09749f1732d572e39b0aaf2ab0e80f9eb3692bc00f18443c2bae381a0392b814", day(11, 28, 20, 5), 1_200_000, CAROL, 1, own_bch, change_bch, Some("dinner with Carol"));

    let mut transactions = btc.txs;
    transactions.extend(bch.txs);
    let coins = vec![
        coin(&transactions, "648d8999", 0, R3, &["kyc"], Lock::ByTag("kyc".into())),
        coin(&transactions, "a16ab47f", 0, R4, &["salary"], Lock::ByPending("13442717".into())),
        coin(&transactions, "e0a970a1", 0, R5, &[], Lock::Free),
        coin(&transactions, "e9be205d", 1, C3, &[], Lock::Free),
        coin(&transactions, "cb585cb9", 0, L1, &[], Lock::ByUser),
        coin(&transactions, "da6b05b2", 1, C2, &[], Lock::ByPending("0582f7d7".into())),
        coin(&transactions, "cdde9e9d", 1, C1, &[], Lock::Free),
        coin(&transactions, "09749f17", 1, change_bch, &[], Lock::Free),
    ];
    let mut portfolio = Portfolio {
        name: "portfolio0".into(),
        description: Some("daily spending".into()),
        created: day(9, 22, 20, 0),
        networks: vec![Network::Btc, Network::Bch],
        transactions,
        coins,
        unused: unused_addresses(),
        synced: Time::at(2026, 12, 21, 10, 40),
    };
    settle_last_coins(&mut portfolio);
    portfolio
}

/// A coin of the output of a transaction of the list, by its short id
fn coin(txs: &[Transaction], short: &str, index: u32, at: Own, tags: &[&str], lock: Lock) -> Coin {
    let tx = txs
        .iter()
        .find(|tx| tx.id.starts_with(short))
        .expect("the coin of a transaction of the mock");
    let line = tx.to.iter().chain(&tx.change).find(|l| l.address == at.0);
    Coin {
        txid: tx.id.clone(),
        index,
        network: tx.network,
        amount: line.map_or(0, |l| l.amount),
        address: at.0.into(),
        path: at.1.into(),
        confirmations: match tx.status {
            Status::Confirmed(n) => n,
            _ => 0,
        },
        tags: tags.iter().map(|t| t.to_string()).collect(),
        lock,
    }
}

/// The invented payments do not spend their coins one by one, so the last
/// coin of each network takes what makes the coins add up to the balance
/// that the transactions give
fn settle_last_coins(portfolio: &mut Portfolio) {
    for network in Network::ALL {
        let balance = portfolio
            .balance_history(network)
            .last()
            .map_or(0, |point| point.1);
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
            last.amount = balance + last.amount - others;
        }
    }
}

#[rustfmt::skip]
fn unused_addresses() -> Vec<Address> {
    let address = |address: &str, network, kind, path: &str, label: Option<&str>, tags: &[&str]| Address {
        address: address.into(),
        network,
        kind,
        path: path.into(),
        label: label.map(Into::into),
        tags: tags.iter().map(|t| t.to_string()).collect(),
    };
    vec![
        address("bc1qetesxsjf99fje2q696gkl7xam5cv0lran49a8k", Network::Btc, Kind::Bip84, "bip84/0/6", None, &[]),
        address("bc1qf7vmha6hqljyhs405efn0hkwj98gz74v86kel2", Network::Btc, Kind::Bip84, "bip84/0/7", Some("for the exchange"), &["kyc"]),
        address("bc1qg83sxnghnw6du9rn2yx0a74q300y2l22zmsjm0", Network::Btc, Kind::Bip84, "bip84/0/8", Some("salary of December"), &["salary"]),
        address("1ExqWGU8LFmemQzHVq6DszGDa3j2K1CsR2", Network::Btc, Kind::Bip44, "bip44/0/2", None, &[]),
        address("1BpEi6DfDAUFd7GtittLSdBeYJvcoaVggu", Network::Btc, Kind::Bip44, "bip44/0/3", Some("gift from Alice"), &["gifts"]),
        address("bitcoincash:qqj22md58nm09vpwsw82fyletkxkq36zxyxh322pru", Network::Bch, Kind::Bip44, "bip44/0/1", None, &[]),
        address("bitcoincash:qr08q88p9etk89wgv05nwlrkm4l0urz4cyl36hh9sv", Network::Bch, Kind::Bip44, "bip44/0/2", None, &[]),
    ]
}

#[rustfmt::skip]
fn savings() -> Portfolio {
    let mut btc = Ledger::new(Network::Btc);
    let r0: Own = ("bc1qm2l6zjex86aea8cepuhghwnk0sdly2lvzz23uf", "bip84/0/0");
    let r1: Own = ("bc1qmtz9cyhf5zqaehgsd3apj2p9692zunjr89xa83", "bip84/0/1");
    btc.receive("0c28fca386c7a227600b2fe50b7cae11ec86d3bf1fbe471be89827e19d72aa1d", day(10, 10, 11, 0), 25_000_000, EXCHANGE, r0, Some("the bonus of the year"));
    btc.tagged(&["kyc"]);
    btc.receive("0e89cc2e4b2b15773d22bbb8ab581cce71e50e03d724b0418223a6441a48dd93", day(12, 2, 9, 30), 3_000_000, EXCHANGE, r1, Some("monthly saving"));
    btc.tagged(&["kyc"]);
    let transactions = btc.txs;
    let coins = vec![
        coin(&transactions, "0c28fca3", 0, r0, &["kyc"], Lock::ByTag("kyc".into())),
        coin(&transactions, "0e89cc2e", 0, r1, &["kyc"], Lock::ByTag("kyc".into())),
    ];
    Portfolio {
        name: "portfolio1".into(),
        description: Some("savings".into()),
        created: day(9, 22, 20, 5),
        networks: vec![Network::Btc],
        transactions,
        coins,
        unused: vec![Address {
            address: "bc1qnx0y3ap8f90px8ykvzt6vhzjpfcadnuvns3qpp".into(),
            network: Network::Btc,
            kind: Kind::Bip84,
            path: "bip84/0/2".into(),
            label: None,
            tags: Vec::new(),
        }],
        synced: Time::at(2026, 12, 17, 8, 15),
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
        unused: Vec::new(),
        synced: Time::at(2026, 12, 21, 10, 40),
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

/// A transaction the send flow builds, as `hw send` shows it before the
/// mnemonic: prepared, not signed, with its nosigHash
pub fn prepared(
    network: Network,
    to: &[(String, u64)],
    rate: u64,
    label: Option<String>,
    tags: Vec<String>,
) -> Transaction {
    let (from, change): (Own, Own) = match network {
        Network::Btc => (
            C1,
            ("bc1qd205vvtzfkty6e6jsv0f3ul88mm6n7pm7kgjvc", "bip84/1/3"),
        ),
        Network::Bch => (
            (
                "bitcoincash:qp3wjpa3tjlj042z2wv7hahsldgwhwy0rq9sywjpyy",
                "bip44/1/0",
            ),
            (
                "bitcoincash:qr95sy3j9xwd2ap32xkykttr4cvcu7as4y0qverfuy",
                "bip44/1/1",
            ),
        ),
    };
    // One input and an output for each recipient, plus the change
    let vsize = if network == Network::Btc {
        110 + 31 * to.len() as u64
    } else {
        192 + 34 * to.len() as u64
    };
    let fee = vsize * rate;
    let paid: u64 = to.iter().map(|(_, amount)| amount).sum();
    let input = (paid + fee).div_ceil(500_000) * 500_000;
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
        kinds: vec![kind_of(from.1)],
        lock_time: TIP,
        to: to
            .iter()
            .map(|(address, amount)| Line {
                address: address.clone(),
                amount: *amount,
                path: None,
            })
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
