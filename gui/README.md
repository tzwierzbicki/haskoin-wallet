# Haskoin Wallet for Linux

The [desktop app](wallet/) opens the active portfolio of `hw`. It can read
balances and search the transaction ledger, including pending payments.
[Prototype 3](prototype3/README.md) is the visual reference. The prototypes
remain standalone demonstrations with invented data.

## Run the desktop app

Use Rust with the 2024 edition, Cargo, GTK 4.22 and libadwaita 1.9 or later,
including development headers and `pkg-config`. Build from this directory
with `cargo build --locked -p hw-gui`. Building and testing the Rust code
requires no Haskell toolchain.

The app starts `hw` from `PATH` with the environment it inherits. Use a
compatible build of `hw` and an already configured, isolated test home.
Use only synthetic portfolios during development. The GUI reads local
data through the usual CLI commands. Normal startup work in `hw` still
applies, including database initialization and automatic maintenance.

After building, the following starts with a fresh offline test home
and no portfolios. The subshell keeps the temporary home local to this run.
The application ID is shared between instances, so close any running copy
first.

```sh
(
  set -eu
  test_home=$(mktemp -d)
  export HOME="$test_home"
  mkdir -m 700 "$HOME/.hw"
  printf '%s\n' 'host-btc = "offline"' 'host-bch = "offline"' \
    'default-type = "bip84"' > "$HOME/.hw/config.toml"
  ./target/debug/hw-gui
)
```

## Work with the ledger

- **Refresh** (F5 or Ctrl+R) reads local data again. Run a sync separately
  in `hw` when you need newer chain data. A failed refresh leaves the last
  successful view visible with a warning.
- Choose a synced network to see its transactions. Ctrl+F searches labels,
  identifiers, directions and tags. Running balances always describe the
  full history. A dash means the value is unavailable or does not apply.
- Select a row to inspect it. In a narrow window, choose **Details** or
  press Enter on the row. Alt+Left returns to the overview.
- Use the bottom bar to change units for this session. The initial setting
  comes from `hw`. Whole coins use the currency of each network.

The app currently follows the CLI's active portfolio. Setup, portfolio
switching, syncing, signing and spending remain in `hw`. The app requests
the full history of one network at a time and keeps it in memory. Reads
run in sequence. Each command sees its own database state.

## Inspect a transaction

Select **Summary**, **Outputs** or **Inputs** in the details pane. The pane
keeps the same width and tab as you move between rows. Copy buttons put
the full identifier, address or spent coin reference on the clipboard.

- **Summary** shows the amount, status, tags, contacts, block, fee and
  fee rate when available. An unsigned payment has an unsigned transaction
  hash. After signing, the pending payment also has a transaction ID.
  A proposed replacement and a replacement observed by the wallet have
  different labels. Expand **Technical details** for the block position,
  account types and lock time.
- **Outputs** groups payments by address. When several outputs pay the
  same address, each amount appears once in its original order. The JSON
  does not specify the order across different addresses. An address in
  this portfolio can be a recipient, so ownership alone cannot identify
  change.
- **Inputs** shows the amount spent from each address and identifies
  individual coins where the wallet supplies their transaction IDs and
  output indexes. Both tabs include account paths, labels, tags and
  nonstandard entries when available.

## Development

See the [design](design.md) for the architecture and later milestones.
The [client tests](hw-client/tests/client.rs) run temporary programs with
synthetic JSON. They require no display, installed wallet or server.
Run these checks in an isolated test home with Cargo's cache configured.

```sh
cargo fmt --check
cargo clippy --locked --all-targets -- -D warnings
cargo test --locked
```

The GTK tests need an isolated display at the default font scale. One
test replaces that display's clipboard. In a private Xvfb session, run
`cargo test --locked -p hw-gui -- --ignored`. These tests use the same
synthetic transactions as the client tests.
