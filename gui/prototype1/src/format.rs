//! Text for the screens: amounts in each unit, times, short ids and
//! addresses. Pure code: nothing here knows of GTK.

use crate::model::{Network, Status, Time, Unit};

const NARROW_SPACE: char = '\u{202f}';

/// The name of a unit on a network: btc and bch are the whole coins
pub fn unit_name(unit: Unit, network: Network) -> &'static str {
    match unit {
        Unit::Coin => network.coin(),
        Unit::Bit => "bit",
        Unit::Sat => "sat",
    }
}

/// An amount in a unit, split in two: the significant figures, and the
/// trailing zeros of the decimals that the screen dims. When every decimal
/// is zero, the point goes with them. Thousands are set apart by a narrow
/// space, so a large count of sat reads at a glance.
pub fn amount_parts(sat: u64, unit: Unit) -> (String, String) {
    let (whole, decimals) = match unit {
        Unit::Coin => (sat / 100_000_000, format!("{:08}", sat % 100_000_000)),
        Unit::Bit => (sat / 100, format!("{:02}", sat % 100)),
        Unit::Sat => (sat, String::new()),
    };
    let whole = group_thousands(whole);
    if decimals.is_empty() {
        return (whole, String::new());
    }
    let significant = decimals.trim_end_matches('0');
    if significant.is_empty() {
        return (whole, format!(".{decimals}"));
    }
    let zeros = &decimals[significant.len()..];
    (format!("{whole}.{significant}"), zeros.to_string())
}

/// An amount with its unit, as one line of plain text
pub fn amount(sat: u64, unit: Unit, network: Network) -> String {
    let (significant, zeros) = amount_parts(sat, unit);
    format!("{significant}{zeros} {}", unit_name(unit, network))
}

/// An amount as one types it in an entry: no unit, no space between the
/// thousands, so that `parse_amount` reads it back
pub fn typed_amount(sat: u64, unit: Unit) -> String {
    let (significant, zeros) = amount_parts(sat, unit);
    format!("{significant}{zeros}").replace(NARROW_SPACE, "")
}

/// An amount as Pango markup: the sign, the significant figures, the
/// trailing zeros dimmed, then the unit, smaller
pub fn amount_markup(sat: u64, unit: Unit, network: Network, sign: &str) -> String {
    let (significant, zeros) = amount_parts(sat, unit);
    let name = unit_name(unit, network);
    format!(
        "{sign}{significant}<span alpha=\"35%\">{zeros}</span> <span alpha=\"60%\" size=\"80%\">{name}</span>"
    )
}

/// An amount typed in a unit, in sat. It has digits, and a point followed
/// by no more decimals than the unit has. None for anything else.
pub fn parse_amount(text: &str, unit: Unit) -> Option<u64> {
    let places = match unit {
        Unit::Coin => 8,
        Unit::Bit => 2,
        Unit::Sat => 0,
    };
    let text = text.trim();
    let (whole, decimals) = text.split_once('.').unwrap_or((text, ""));
    let digits = |s: &str| s.chars().all(|c| c.is_ascii_digit());
    let empty = whole.is_empty() && decimals.is_empty();
    if empty || !digits(whole) || !digits(decimals) || decimals.len() > places {
        return None;
    }
    let whole: u64 = if whole.is_empty() {
        0
    } else {
        whole.parse().ok()?
    };
    let decimals: u64 = format!("{decimals:0<places$}").parse().unwrap_or(0);
    whole
        .checked_mul(10u64.pow(places as u32))?
        .checked_add(decimals)
}

fn group_thousands(n: u64) -> String {
    let digits = n.to_string();
    let mut out = String::new();
    for (i, digit) in digits.chars().enumerate() {
        if i > 0 && (digits.len() - i).is_multiple_of(3) {
            out.push(NARROW_SPACE);
        }
        out.push(digit);
    }
    out
}

/// The short id of a transaction: the first 8 hex digits of its txid
pub fn short_id(id: &str) -> &str {
    &id[..id.len().min(8)]
}

/// An address in groups of four characters, as `contacts` shows it, for a
/// reader who compares it with another copy
pub fn address_groups(address: &str) -> String {
    let chars: Vec<char> = address.chars().collect();
    chars
        .chunks(4)
        .map(|group| group.iter().collect::<String>())
        .collect::<Vec<_>>()
        .join(" ")
}

/// An address cut in its middle, for a row with no room for all of it
pub fn cut_address(address: &str) -> String {
    let chars: Vec<char> = address.chars().collect();
    if chars.len() <= 16 {
        return address.to_string();
    }
    let head: String = chars[..8].iter().collect();
    let tail: String = chars[chars.len() - 6..].iter().collect();
    format!("{head}…{tail}")
}

const MONTHS: [&str; 12] = [
    "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec",
];
const MONTH_NAMES: [&str; 12] = [
    "January",
    "February",
    "March",
    "April",
    "May",
    "June",
    "July",
    "August",
    "September",
    "October",
    "November",
    "December",
];
const WEEKDAYS: [&str; 7] = [
    "Monday",
    "Tuesday",
    "Wednesday",
    "Thursday",
    "Friday",
    "Saturday",
    "Sunday",
];

/// The short name of the month of a time, as Nov
pub fn month(time: Time) -> &'static str {
    MONTHS[time.date().1 as usize - 1]
}

/// The time of day, as 17:45
pub fn clock(time: Time) -> String {
    let (hour, minute, _) = time.clock();
    format!("{hour:02}:{minute:02}")
}

/// A date as hw writes it: 13 Nov 2026
pub fn date(time: Time) -> String {
    let (year, month, day) = time.date();
    format!("{day} {} {year}", MONTHS[month as usize - 1])
}

/// A date and a time to the second, as the transaction view of hw has it
pub fn date_time(time: Time) -> String {
    let (hour, minute, second) = time.clock();
    format!("{} {hour:02}:{minute:02}:{second:02}", date(time))
}

/// The heading of a day of the activity: Today, Yesterday, the day of the
/// week and its date, and the year only when it is not this year
pub fn day_heading(time: Time, now: Time) -> String {
    match now.day() - time.day() {
        0 => "Today".to_string(),
        1 => "Yesterday".to_string(),
        _ => {
            let (year, month, day) = time.date();
            let weekday = WEEKDAYS[time.weekday() as usize];
            let month = MONTH_NAMES[month as usize - 1];
            if year == now.date().0 {
                format!("{weekday} {day} {month}")
            } else {
                format!("{weekday} {day} {month} {year}")
            }
        }
    }
}

/// How long ago a time was, in the largest whole unit
pub fn ago(time: Time, now: Time) -> String {
    let seconds = (now.0 - time.0).max(0);
    let (count, unit) = match seconds {
        0..60 => return "just now".to_string(),
        60..3_600 => (seconds / 60, "minute"),
        3_600..86_400 => (seconds / 3_600, "hour"),
        _ => (seconds / 86_400, "day"),
    };
    format!("{} ago", plural(count, unit))
}

/// A count and its noun, with an s when the count is not one, or es
/// after an s, as in addresses
pub fn plural(count: impl Into<i64>, noun: &str) -> String {
    let count = count.into();
    let ending = if noun.ends_with('s') { "es" } else { "s" };
    if count == 1 {
        format!("1 {noun}")
    } else {
        format!("{count} {noun}{ending}")
    }
}

/// The status of a transaction in words
pub fn status(status: Status) -> String {
    match status {
        Status::Confirmed(n) => plural(n, "confirmation"),
        Status::Unconfirmed => "unconfirmed".into(),
        Status::NotSigned => "not signed".into(),
        Status::Signed => "signed, not sent".into(),
    }
}

/// A fee rate in satoshis per virtual byte
pub fn fee_rate(rate: u64) -> String {
    format!("{rate} sat/vB")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_quarter_of_a_coin_dims_six_zeros() {
        // 25000000 sat is 0.25000000 btc: "0.25", then "000000"
        assert_eq!(
            amount_parts(25_000_000, Unit::Coin),
            ("0.25".to_string(), "000000".to_string())
        );
    }

    #[test]
    fn a_whole_coin_dims_its_point_with_the_zeros() {
        // 100000000 sat is 1.00000000 btc
        assert_eq!(
            amount_parts(100_000_000, Unit::Coin),
            ("1".to_string(), ".00000000".to_string())
        );
    }

    #[test]
    fn an_amount_with_eight_significant_decimals_dims_nothing() {
        assert_eq!(
            amount_parts(22_261, Unit::Coin),
            ("0.00022261".to_string(), String::new())
        );
    }

    #[test]
    fn nothing_is_zero_coins_with_its_zeros_dimmed() {
        assert_eq!(
            amount_parts(0, Unit::Coin),
            ("0".to_string(), ".00000000".to_string())
        );
    }

    #[test]
    fn a_bit_has_two_decimals() {
        // 22260 sat / 100 = 222.60 bit
        assert_eq!(
            amount_parts(22_260, Unit::Bit),
            ("222.6".to_string(), "0".to_string())
        );
    }

    #[test]
    fn thousands_of_sat_are_set_apart_by_a_narrow_space() {
        // 25000000 sat
        assert_eq!(
            amount_parts(25_000_000, Unit::Sat),
            ("25\u{202f}000\u{202f}000".to_string(), String::new())
        );
    }

    #[test]
    fn an_amount_on_bitcoin_cash_is_in_bch() {
        // 50000 sat is 0.00050000 bch
        assert_eq!(amount(50_000, Unit::Coin, Network::Bch), "0.00050000 bch");
    }

    #[test]
    fn bits_and_sats_have_the_same_name_on_both_chains() {
        assert_eq!(amount(150, Unit::Bit, Network::Bch), "1.50 bit");
        assert_eq!(amount(150, Unit::Sat, Network::Btc), "150 sat");
    }

    #[test]
    fn the_markup_of_an_amount_dims_its_zeros_and_its_unit() {
        // 22260 sat is 0.00022260 btc: "0.0002226", then "0"
        assert_eq!(
            amount_markup(22_260, Unit::Coin, Network::Btc, "−"),
            "−0.0002226<span alpha=\"35%\">0</span> <span alpha=\"60%\" size=\"80%\">btc</span>"
        );
    }

    #[test]
    fn an_amount_typed_in_btc_is_read_in_sat() {
        // 0.0002 btc × 100000000 = 20000 sat
        assert_eq!(parse_amount("0.0002", Unit::Coin), Some(20_000));
        // 1.5 btc = 150000000 sat
        assert_eq!(parse_amount("1.5", Unit::Coin), Some(150_000_000));
        assert_eq!(parse_amount(".5", Unit::Coin), Some(50_000_000));
    }

    #[test]
    fn an_amount_typed_in_bit_or_sat_is_read_in_sat() {
        // 222.6 bit × 100 = 22260 sat
        assert_eq!(parse_amount("222.6", Unit::Bit), Some(22_260));
        assert_eq!(parse_amount("546", Unit::Sat), Some(546));
    }

    #[test]
    fn an_amount_for_an_entry_has_no_unit_and_no_spaces() {
        // 1664097 sat is 0.01664097 btc, 16640.97 bit
        assert_eq!(typed_amount(1_664_097, Unit::Coin), "0.01664097");
        assert_eq!(typed_amount(1_664_097, Unit::Bit), "16640.97");
        assert_eq!(typed_amount(1_664_097, Unit::Sat), "1664097");
    }

    #[test]
    fn an_amount_with_too_many_decimals_or_other_signs_is_not_read() {
        assert_eq!(parse_amount("0.000000001", Unit::Coin), None);
        assert_eq!(parse_amount("1.5", Unit::Sat), None);
        assert_eq!(parse_amount("1,5", Unit::Coin), None);
        assert_eq!(parse_amount("-1", Unit::Coin), None);
        assert_eq!(parse_amount("", Unit::Coin), None);
        assert_eq!(parse_amount(".", Unit::Coin), None);
    }

    #[test]
    fn a_short_id_is_the_first_eight_hex_digits() {
        assert_eq!(
            short_id("8d9d52e56cbaafc4f2705852018b2211faae911f125be96282a693c663215a1a"),
            "8d9d52e5"
        );
    }

    #[test]
    fn an_address_reads_in_groups_of_four() {
        assert_eq!(
            address_groups("1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU"),
            "1JCq 8Aa9 d9rg 4T4X V93R V3DM xd5u 7GkS SU"
        );
    }

    #[test]
    fn a_long_address_is_cut_in_its_middle() {
        assert_eq!(
            cut_address("bc1qw508d6qejxtdg4y5r3zarvary0c5xw7kv8f3t4"),
            "bc1qw508…v8f3t4"
        );
    }

    #[test]
    fn a_date_and_time_reads_as_in_the_transaction_view() {
        let time = Time::at(2026, 11, 13, 17, 45);
        assert_eq!(date_time(time), "13 Nov 2026 17:45:00");
        assert_eq!(clock(time), "17:45");
    }

    #[test]
    fn the_days_of_the_activity_are_named_from_today() {
        let now = Time::at(2026, 12, 21, 10, 42);
        assert_eq!(day_heading(Time::at(2026, 12, 21, 8, 0), now), "Today");
        assert_eq!(day_heading(Time::at(2026, 12, 20, 23, 0), now), "Yesterday");
        assert_eq!(
            day_heading(Time::at(2026, 12, 14, 9, 0), now),
            "Monday 14 December"
        );
        assert_eq!(
            day_heading(Time::at(2025, 12, 31, 9, 0), now),
            "Wednesday 31 December 2025"
        );
    }

    #[test]
    fn a_sync_two_minutes_ago_says_so() {
        let now = Time::at(2026, 12, 21, 10, 42);
        assert_eq!(ago(Time::at(2026, 12, 21, 10, 40), now), "2 minutes ago");
        assert_eq!(ago(Time::at(2026, 12, 21, 9, 42), now), "1 hour ago");
        assert_eq!(ago(Time::at(2026, 12, 17, 10, 0), now), "4 days ago");
        assert_eq!(ago(now, now), "just now");
    }

    #[test]
    fn a_status_says_where_a_transaction_is() {
        assert_eq!(status(Status::Confirmed(1)), "1 confirmation");
        assert_eq!(status(Status::Confirmed(3)), "3 confirmations");
        assert_eq!(status(Status::Signed), "signed, not sent");
    }

    #[test]
    fn a_count_names_its_noun_in_the_plural_but_for_one() {
        assert_eq!(plural(1, "coin"), "1 coin");
        assert_eq!(plural(0, "coin"), "0 coins");
        assert_eq!(plural(2, "address"), "2 addresses");
    }

    #[test]
    fn a_fee_rate_is_in_sat_per_virtual_byte() {
        assert_eq!(fee_rate(10), "10 sat/vB");
    }
}
