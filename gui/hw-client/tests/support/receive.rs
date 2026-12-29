use super::support::FakeHw;

pub const FIRST: &str = include_str!("../fixtures/receiving-first.json");
pub const LATEST: &str = include_str!("../fixtures/receiving-latest.json");
pub const RECEIVED: &str = include_str!("../fixtures/receive.json");
pub const LATEST_ARGS: &str = "addresses --in-wallet bc560f95 --in-portfolio 0 --network btc --type bip84 --max 1 --no-reverse --json";
pub const RECEIVE_ARGS: &str =
    "receive --in-wallet bc560f95 --in-portfolio 0 --network btc --type bip84 --json";

pub fn latest(reply: &str) -> FakeHw {
    FakeHw::serving(&[(LATEST_ARGS, reply, 0)])
}

pub fn issuing(reply: &str, status: i32) -> FakeHw {
    FakeHw::new(&format!(
        r#"
printf '%s\n' "$*" >> "$0.calls"
case "$*" in
  '{RECEIVE_ARGS}')
    cat <<'REPLY'
{reply}
REPLY
    exit {status};;
  *) exit 91;;
esac
"#
    ))
}
