use super::{CONFIG_ARGS, PORTFOLIOS_ARGS, support::FakeHw};

pub const LEDGER: &str = include_str!("../fixtures/ledger-portfolios.json");
pub const PARTIAL: &str = include_str!("../fixtures/partial-portfolios.json");
pub const ZERO: &str = include_str!("../fixtures/zero-portfolios.json");

pub fn portfolios(reply: &str) -> FakeHw {
    FakeHw::serving(&[
        (
            CONFIG_ARGS,
            r#"{"type":"showconfig","settings":[{"key":"unit","value":"sat"},{"key":"host-btc","value":"offline"},{"key":"host-bch","value":"offline"}],"activeportfolio":{"wallet":0,"portfolio":0}}"#,
            0,
        ),
        (PORTFOLIOS_ARGS, reply, 0),
    ])
}

pub fn assert_invalid(reply: &serde_json::Value) {
    let fake = portfolios(&reply.to_string());
    assert!(matches!(
        fake.client().overview(),
        Err(hw_client::Error::InvalidResponse {
            command: "portfolios"
        })
    ));
}
