# The GUI of hw: design

Status: draft, at the prototype stage (December 2026). This page records the
decisions about the desktop app of `hw` and the reasons for them. The
prototypes in this folder show the screens with invented data: they do not
run `hw` yet.

## What the GUI is

The GUI is a desktop app for Linux. It does what the command line of `hw`
does, for people who prefer windows to a terminal. It uses the same words as
`hw` (portfolio, wallet, tag, contact, pending transaction, short id,
incoming, outgoing), so that the manual, the command line and the GUI agree.

It runs on Linux only: `hw` builds only on Unix, and the GUI needs `hw`.

## The GUI runs `hw`; it does not link its library

The GUI is a separate program. It runs `hw` as a child process and reads its
answers in JSON (`--json`). It never imports a Haskell module of `hw`.

```
┌──────────────────────┐   arguments, secrets on stdin   ┌───────────────┐
│ GUI (Rust, GTK4,     │ ───────────────────────────────▶│ hw --json     │
│ libadwaita)          │ ◀───────────────────────────────│ database,     │
│ screens, no wallet   │   JSON answers, questions,      │ keys, store,  │
│ rules                │   progress                      │ all the rules │
└──────────────────────┘                                 └───────────────┘
```

Why:

- **The rules stay in one place.** The rules of payments, tag locks,
  refusals and backups are in `hw` and in its tests. A GUI that called the
  library could skip a check, or copy it and drift from it.
- **It is the safest choice for the user.** One program touches the keys,
  the database and the server. The GUI holds a secret only while it passes
  it to `hw` on stdin, and never writes it anywhere.
- **The interface exists.** Every command takes `--json`. Every failure exits
  with code 1 and says why in its JSON answer. The GUI is a script of `hw`
  like any other.
- **The toolkit is free.** The GUI can use the best toolkit for Linux, in the
  language that suits it best, whatever `hw` is written in.

What we reject: a GUI in Haskell that imports the modules of `hw`. It would
couple the GUI to the inner structure of `hw`, and the bindings of GTK4 for
Haskell are weak (see below).

## What `hw` needs before the GUI can run it

The prototype does not need these. The real GUI does. Each is a change to
`hw`, with its own design, tests and manual pages.

1. **Reads during a sync.** Every command of `hw` takes the write lock of the
   database for its whole run, reads too (`runDB`). A sync keeps the lock
   while it waits on the server. Another command waits 3 seconds, then fails
   with "The database is in use by another hw command". A GUI must refresh
   its views during a sync. The database is in WAL mode, which lets reads
   run beside a writer: the listings could read without the write lock.
2. **Questions as JSON.** Most questions of `hw` have an option that answers
   them in advance, such as `--yes`, and the GUI asks the user before it runs
   the command. Two questions have no option on purpose: the scan question of
   `sync` and `recover`, and the question of `bumpfee` about which recipient
   pays alone. Without a terminal, `hw` writes its questions as text on
   stderr. The GUI needs each question as a JSON message with its choices,
   and gives the answer back on stdin.
3. **Progress as JSON.** The status line of a sync goes to stderr, and only
   on a terminal. The GUI needs the steps of a sync as JSON lines, to show
   them while the sync runs.
4. **The JSON answers as a public interface.** The GUI depends on the JSON
   answers, so a change to one can break it. They need a written description
   and a rule for changes. Before the release of 0.10, the JSON words can
   still change freely.
5. **A command that waits for a change** (`hw wait --json`, see [How the GUI
   learns that the wallet changed](#how-the-gui-learns-that-the-wallet-changed)),
   and the route of haskoin-indexer behind it. It must not hold the lock of
   the database while it waits (point 1), or no other command could run
   beside it. When it ends without a change, its answer says why: the indexer
   stopped, does not answer, or is still in its first sync, whose progress
   `hw indexerstatus` gives. The GUI then knows whether to wait again, to
   show the progress or to show an error.

Secrets need no change: `hw` reads them on stdin, one line each, and that
works through a pipe.

## How the GUI learns that the wallet changed

`hw` runs, answers and exits, so it always reads the state of the moment.
The GUI stays open: it must learn that a payment came in, without a sync
every few seconds.

Decided:

- **The sync stays as it is.** It compares states: `hw` asks the balances of
  all its addresses and looks closer at those that changed. A sync repairs
  whatever an earlier one missed, so there is no list of events to keep, to
  number or to ask for again. A notice only says when to sync; it carries no
  data of the wallet.
- **The GUI talks to `hw` alone**, here too. It runs a command that waits,
  such as `hw wait --json` (a working name), which ends when the wallet has
  changed. Then it runs `hw sync --json`, and waits again. `hw` knows how to
  reach the indexer; the GUI does not.
- **The one who wants to know asks.** The GUI runs `hw`, and `hw` asks the
  indexer. The indexer never calls `hw` or the GUI: it would be a dependency
  in a circle.
- **Only what touches the wallet is a change.** That is a transaction of the
  wallet that is new, in the mempool or in a block, that moves from the
  mempool into a block, that disappears (replaced, for example), or whose
  block another one replaces. A block with nothing for the wallet is no
  change.

```
GUI ── hw wait --json ──▶ hw ── GET /notify-me?seen=TOKEN ──▶ indexer of hw
                                                              (waits for a change)
GUI ◀──── "changed" ───── hw ◀──────── the new token ──────── indexer of hw
GUI ── hw sync --json ──▶ hw ── the questions of any sync ──▶ indexer of hw
```

Proposed, for the indexer of `hw` (wallet mode of haskoin-indexer, which
knows the addresses of the wallet):

- **A token names a state of the wallet**, not an event: for example a hash
  of the wallet's transactions, each with its block or as unconfirmed. `hw`
  sends the last token that it knows. If the state is another one, the answer
  comes at once; if not, the indexer holds the request until something
  changes, or gives the same token after about 30 seconds, and `hw` asks
  again.
- **So nothing is missed.** After a lost connection, a computer that slept or
  a restart of the indexer, the first question finds that the token is
  another one. The indexer remembers nothing about who asks.
- **`hw` keeps the token of its last sync** in its database, and takes it
  before the sync asks its first question, as it does with the best block. A
  change during the sync then causes one more sync. A change while the GUI was
  closed ends the first `hw wait` at once, so a start is no special case.
- **It is plain HTTP**, a request that is answered late, with no WebSocket.
  The path `/notify-me` is a working name.

What follows for the screens:

- **Confirmations grow without a notice.** The GUI computes them from the
  height of the transaction and the best height, and needs no sync for it. It
  asks for the best height from time to time while it shows such a number.
- **A quiet wallet is not out of date.** Its last sync may be hours old and
  still show everything. The status bar of the prototypes says "Synced 2
  minutes ago"; it must also say whether the GUI is waiting for changes.

What we reject:

- Events that carry the changes. A client that missed one must notice it and
  ask for it again, so the server must keep them and number them.
- The way of the Electrum protocol, where a wallet subscribes to each address
  and gets a fingerprint of its history at each change. It compares states
  too, but the server keeps the addresses of each connection. That is made
  for servers with the wallets of many people; the indexer of `hw` already
  knows the only wallet that it serves.
- An indexer that runs `hw sync` itself: see the circle above.

## Language and toolkit

Rust, with [gtk4-rs](https://gtk-rs.org/) and libadwaita, the toolkit and
the style of GNOME. Ubuntu 26.04 has GTK 4.22 and libadwaita 1.9.

- **The bindings are the best after C.** The GTK team keeps gtk4-rs, it has
  a tutorial book, and many recent GNOME apps use it.
- **The screens are mostly lists**: transactions, coins, addresses, contacts.
  The list widgets of GTK4 need an object type for each row, which Rust
  makes easy and Haskell makes clumsy.
- **The JSON maps to types.** With `serde`, each answer of `hw` becomes a
  Rust enum with fields, as Aeson does in Haskell.
- **The language keeps the programs apart.** Rust code cannot import the
  Haskell library, even by mistake.

The cost: a second toolchain (`cargo`, `rustfmt`, `clippy`) and a CI job of
its own, since the shared workflow of jprupp/tools is for Haskell.

What we reject:

- Haskell with gi-gtk4: the bindings are generated, with the C reference as
  their documentation. gi-adwaita is not in the Stackage snapshot, and the
  one declarative wrapper is for GTK3 and no longer kept.
- Python with PyGObject: too weakly typed for a wallet.
- C or Vala: not memory safe, and Vala has a small community.
- Qt: it suits an app for several systems. On Linux only, GTK4 and
  libadwaita fit the GNOME desktop better.

## The structure of the program

Each prototype starts the structure that the real GUI keeps. The views
stay; the invented data gives way to the answers of `hw`. The paths below
are in the folder of a prototype.

- `src/model.rs`: the data the screens show, as plain types. Later, the
  types of the JSON answers of `hw`. Pure code.
- `src/format.rs`: amounts in each unit, times, short ids. Pure code, with
  unit tests.
- `src/mock.rs`: the invented data of the prototype. The client of `hw`
  takes its place.
- `src/ui/`: one module for each screen, and `widgets.rs` for the parts they
  share (an amount, a tag, the logo, a QR code, a chart).
- `src/style.css`: the style of the app, on top of libadwaita, and
  `src/style-dark.css`, the colours of the dark style.

Later, `src/hw/` holds the client of `hw`: it runs a command, passes the
secrets on stdin, reads the questions and the progress, and decodes the
answer. It is the only IO part that touches `hw`, and it stays small.

## The prototypes

Each prototype is a crate of the Cargo workspace in this folder, with
invented data and no call to `hw`. Each tries a look for the same screens:

- `prototype1/`: cards, large figures and a friendly look ("modern, smart
  and fun"). Kept for its ideas.
- `prototype2/`: the look of professional accounting software: tables in
  columns, an inspector beside them, sober colours.
- [Prototype 3](prototype3/README.md) gives the portfolio overview the full
  page. Its ledger has a fixed inspector, filtered totals and a compact
  view. A payment gets a separate review before simulated signing.
  It shares the model and unchanged screens of Prototype 2.

Each one's `README.md` describes its look and its screens.

## Open questions

- The name of the app and its application id. The prototypes use
  "Haskoin Wallet" and `com.haskoin.Wallet.PrototypeN` as working choices:
  each prototype has its own id, so they can run at the same time.
- Whether the GUI lives in this repository for good, and how it is packaged
  (a Debian package, a Flatpak).
- The setup on a first run, and the offline computer: a GUI that only signs.
- `hw wait` on a network whose server is a haskoin-store and not the indexer
  of `hw`: it has no such route. The GUI could sync at an interval there, or
  offer the button alone.
- `hw wait` with several networks, each with its own indexer: one command
  that waits on all of them and names the one that changed, or one command
  for each network.
- Where the GUI reads the best height for the confirmations: `hw
  indexerstatus` has the block of the index, for a network with an indexer. A
  mined coin that reaches its 100 confirmations also becomes spendable
  without a notice, and `hw` counts that at its next sync.
