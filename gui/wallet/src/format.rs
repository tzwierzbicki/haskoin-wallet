//! Amounts stay in satoshis until they reach a label.

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Unit {
    #[default]
    Coin,
    Bit,
    Sat,
}

impl Unit {
    pub fn configured(unit: &str) -> Self {
        match unit {
            "bit" => Self::Bit,
            "sat" => Self::Sat,
            _ => Self::Coin,
        }
    }
}

pub fn network_name(network: &str) -> &str {
    match network {
        "btc" => "Bitcoin",
        "bch" => "Bitcoin Cash",
        "btctest" => "Bitcoin testnet 3",
        "btctest4" => "Bitcoin testnet 4",
        "btcreg" => "Bitcoin regtest",
        "bchtest3" => "Bitcoin Cash testnet 3",
        "bchtest4" => "Bitcoin Cash testnet 4",
        "bchreg" => "Bitcoin Cash regtest",
        other => other,
    }
}

pub fn unit_name(network: &str, unit: Unit) -> &str {
    match unit {
        Unit::Coin if network.starts_with("bch") => "bch",
        Unit::Coin if network.starts_with("btc") => "btc",
        Unit::Coin => network,
        Unit::Bit => "bit",
        Unit::Sat => "sat",
    }
}

pub fn amount(value: u64, unit: Unit) -> String {
    total(value.into(), unit)
}

/// Repeated transfers can take a ledger total beyond the range of one amount.
pub fn total(value: u128, unit: Unit) -> String {
    let (scale, places) = match unit {
        Unit::Coin => (100_000_000, 8),
        Unit::Bit => (100, 2),
        Unit::Sat => (1, 0),
    };
    let mut whole = (value / scale).to_string();
    for index in (1..whole.len()).rev().skip(2).step_by(3) {
        whole.insert(index, '\u{202f}');
    }
    if places == 0 {
        whole
    } else {
        format!("{whole}.{:0places$}", value % scale)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn one_satoshi_is_exact_in_each_unit() {
        assert_eq!(amount(1, Unit::Coin), "0.00000001");
        assert_eq!(amount(1, Unit::Bit), "0.01");
        assert_eq!(amount(1, Unit::Sat), "1");
    }

    #[test]
    fn whole_coins_keep_the_currency_of_each_network() {
        assert_eq!(unit_name("btc", Unit::configured("bch")), "btc");
        assert_eq!(unit_name("bchtest4", Unit::configured("btc")), "bch");
    }

    #[test]
    fn group_whole_digits_in_threes_without_rounding() {
        assert_eq!(amount(123456789012345, Unit::Coin), "1 234 567.89012345");
    }

    #[test]
    fn a_total_above_64_bits_keeps_every_satoshi() {
        assert_eq!(
            total(18_446_744_073_709_551_616, Unit::Coin),
            "184 467 440 737.09551616"
        );
    }
}
