# The GUI of hw: design

Status: draft, at the prototype stage (December 2026). This page records the
decisions about the desktop app of `hw` and the reasons for them. The
prototype in this folder shows the screens with invented data: it does not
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

Secrets need no change: `hw` reads them on stdin, one line each, and that
works through a pipe.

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

The prototype starts the structure that the real GUI keeps. The views stay;
the invented data gives way to the answers of `hw`.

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

## The look and feel

The brief: modern, smart and fun to use.

- **Modern.** libadwaita and the GNOME guidelines: a sidebar that folds on a
  narrow window, header bars, cards, toasts with Undo, light and dark styles.
  Amounts use figures of one width, so the columns line up.
- **Smart.** The overview says what needs the user: a transaction that waits
  for a signature, transactions without a tag, a wallet not synced for days.
  Each comes with the button that does it. The send screen offers contacts as
  you type, and the fee rates of recent blocks (`fees`) as three choices.
  Before signing, it shows the transaction as `hw` shows it.
- **Fun.** A click on an amount changes the unit (btc, bit, sat). The balance
  chart follows the payments. Tags have their colours. The logo of `hw`, the
  bits of h and w in cyan, gives the app its colour. A payment sent ends on a
  short animation.
- **Safe.** The mnemonic and the passphrase are typed in a dialog, hidden,
  and are never kept. A command that cannot be undone says so before the
  user confirms, in the words of `hw`.

## The screens of the prototype

- **Overview**: the balance, by network; what needs attention; a chart of the
  balance; the last transactions.
- **Activity**: the transactions by day, with a search and filters (incoming,
  outgoing, pending, without a tag, by tag). A transaction opens its details,
  with the actions that fit it: sign, export, delete, bump the fee.
- **Send**: recipients and amounts, then the fee rate, then the review and
  the mnemonic, or a file for an offline computer.
- **Receive**: a new address with its QR code, label and tags.
- **Coins**: the coins, with a switch to lock each one.
- **Contacts**, **Tags**: the address book and the tags.
- **Preferences**: the unit, the networks shown, the server of each network.
- The **portfolio switcher** at the top of the sidebar, and the **sync** at
  its bottom, with its progress and an example of a question of `hw`.

## Open questions

- The name of the app and its application id. The prototype uses
  "Haskoin Wallet" and `com.haskoin.Wallet` as working choices.
- Whether the GUI lives in this repository for good, and how it is packaged
  (a Debian package, a Flatpak).
- The setup on a first run, and the offline computer: a GUI that only signs.
