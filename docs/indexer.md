# The indexer

This page is part of the [manual of `hw`](README.md).

`hw` learns about the chain of each network from a server: which
transactions paid your addresses, and which coins you hold. That server sees
your addresses. In place of a server, `hw` can run an indexer on your own
computer: a node of the network, and an index of the accounts of your
wallets. No other server then sees your addresses, and `hw` asks no one but
itself.

The indexer is [haskoin-indexer](https://github.com/tzwierzbicki/haskoin-indexer),
in its wallet mode. It is part of `hw`, so you install nothing else. It runs
on `btc`, `bch`, `btctest4`, `bchtest4`, `btcreg` and `bchreg`: one indexer
for each network. It does not run on `btctest` and `bchtest3`, which are
deprecated.

## What it needs

- **Room on the drive.** The node keeps few blocks: it deletes each block
  once the index has read it. On `btc`, the node needs 22 GB and the index
  9 GB. On `bch`, 10 GB and 6 GB. The test networks need 2 GB or 3 GB.
- **Time.** The node downloads the whole chain first, which takes hours, or
  days on a slow computer or line. Until this first sync ends, the indexer
  answers nothing about your addresses.
- **A node program.** The node of `btc` and of the test networks of Bitcoin is
  `bitcoind` of Bitcoin Core. That of `bch` and of the test networks of
  Bitcoin Cash is `bitcoind` of Bitcoin Cash Node. `hw` takes the `bitcoind`
  of your `PATH`. When there is none, it downloads Bitcoin Core 32.1 or
  Bitcoin Cash Node 29.2.0 from its publisher into `~/.hw/indexer/programs`,
  and checks its SHA-256.
- **systemd, best.** On Linux, the systemd of your user runs the indexer in
  the background, and starts it at each login. Without it, you run
  [`runindexer`](#hw-runindexer) yourself.

## How `hw` uses it

Each indexer has its folder, `~/.hw/indexer/NET`, which holds its index, the
blocks of its node in `node`, and two files of `hw`:

- `hw-accounts`, the accounts the indexer follows: every account of every
  portfolio on the network, as a descriptor of public keys. `hw` writes it
  again after each command that adds portfolios, and the indexer reads it at
  each start.
- `hw-new-sync`, which is there when the next start must read the whole chain
  again ([`resyncindexer`](#hw-resyncindexer)).

The indexer answers `hw` at a port of this computer, `127.0.0.1`, as a
haskoin-store answers:

| Network | Address |
|---|---|
| `btc` | `http://127.0.0.1:3100/` |
| `bch` | `http://127.0.0.1:3101/` |
| `btctest4` | `http://127.0.0.1:3102/` |
| `bchtest4` | `http://127.0.0.1:3103/` |
| `btcreg` | `http://127.0.0.1:3104/` |
| `bchreg` | `http://127.0.0.1:3105/` |

`hw` asks the indexer about a network when the key `host-NET` of the
configuration is `local`, in place of the address of a server:

```console
$ hw setconfig --host btc=local
host-btc: local
Written to /home/you/.hw/config.toml
```

When the indexer does not answer, a command that needs the chain says so,
and names the command that says why:

```console
$ hw sync --network btc
Error: The store at http://127.0.0.1:3100/ could not be reached: the connection
failed. It is the indexer that hw runs for btc, which may not run. To see why:
  hw indexerstatus --network btc
```

[The setup](configuration.md#the-setup) proposes the indexer, and writes
`local` for each network that has one. No command of the indexer changes the
configuration. So you can keep a server while the first sync runs, and
switch to the indexer once it ends.

**A new portfolio.** [`newportfolio`](wallets-and-portfolios.md#hw-newportfolio),
[`recover`](wallets-and-portfolios.md#hw-recover) and
[`importwallet`](wallets-and-portfolios.md#hw-importwallet) add accounts on
every network. `hw` then writes the accounts of each network that has an
indexer, and restarts its service, which stops the node first and takes
minutes. A message on stderr says so. An account with no transaction yet is
followed from that start. An account that has transactions before the first
sync of the indexer needs a new first sync: [`indexerstatus`](#hw-indexerstatus)
counts the addresses the indexer refuses until then.

## `hw startindexer`

`hw startindexer` sets up the indexer of a network, and starts it. Without
`--network`, it works on the default network.

The first time, it says what the set-up costs, and asks first. `--yes`
answers yes, for a script:

```console
$ hw startindexer --network btc
hw sets up an indexer of btc in /home/you/.hw/indexer/btc: an index of the
accounts of your wallets, and a node of Bitcoin Core that hw runs. No other
server then sees your addresses.
The node downloads the whole chain of btc first, which takes hours, or days on a
slow computer or line. It needs 22 GB on the drive, and the index 9 GB.
An account with transactions that you add after the first sync needs a new first
sync, which hw resyncindexer starts. An account with no transaction yet can be
added at any time.
hw downloads Bitcoin Core from its publisher into
/home/you/.hw/indexer/programs, and checks it.
The indexer then runs in the background, as a service of systemd, which starts
it at each login.
Set up the indexer of btc? [y/N] y
The indexer of btc is set up.

The indexer of btc runs in the background, as a service of systemd. Its first
sync takes hours, or days. To see how far it is:
  hw indexerstatus --network btc

hw asks https://api.haskoin.com/btc/ about btc until you switch to the indexer,
best once its first sync ends:
  hw setconfig --host btc=local
```

It refuses before its question when the database has no wallet, on a network
the indexer does not run on, and when the drive has too little room:

```console
$ hw startindexer --network btc
Error: The drive of /home/you/.hw/indexer/btc/node has 29 GB free, and the
indexer of btc needs 31 GB there: 22 GB for its node, and 9 GB for its index.
Free some room on that drive.
```

To give the indexer another drive, move `~/.hw` there, as
[Keep `~/.hw` on another disk](configuration.md#keep-hw-on-another-disk)
says.

**The service.** `startindexer` writes the unit
`~/.config/systemd/user/hw-indexer-NET.service`, and enables and starts it
with `systemctl --user`. The unit runs [`hw runindexer`](#hw-runindexer)
with the path of this `hw`, and with the `PATH` of the command, so that the
service finds the `bitcoind` that you find. It gives the node 15 minutes to
stop, and starts the indexer again after a failure, five times in half an
hour at most. To keep the indexer running after you log out, turn lingering
on, with `loginctl enable-linger`.

**Without systemd.** On a computer without systemd of the user, `startindexer`
sets the indexer up, and gives the command that runs it:

```console
$ hw startindexer --network btc --yes
The indexer of btc is set up.

This computer has no systemd of the user. Run the indexer with this command, in
your own way, and keep it running:
  /usr/local/bin/hw runindexer --network btc

hw asks https://api.haskoin.com/btc/ about btc until you switch to the indexer,
best once its first sync ends:
  hw setconfig --host btc=local
```

**Once set up.** `startindexer` on an indexer set up already asks nothing. It
writes the accounts again, and starts the service when it does not run.

## `hw stopindexer`

`hw stopindexer` stops the service of the indexer of a network, and keeps it
from starting at the next login. The indexer stops its node first, which
writes its data to the drive and can take minutes: `stopindexer` waits until
it is done. [`startindexer`](#hw-startindexer) starts it again, with its
index and its blocks. Without systemd, stop your `hw runindexer` with Ctrl-C
or `kill`.

## `hw indexerstatus`

`hw indexerstatus` shows the indexer of each network that has one, or of the
network that `--network` names, and changes nothing:

```console
$ hw indexerstatus
Indexer of btc
  Folder  : /home/you/.hw/indexer/btc
  Index   : set up
  Service : runs
  Sync    : ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━  synced, block 870000
  Health  : follows the chain
  Asked   : hw asks this indexer
```

- **Sync** is a bar of how far the index has read the chain. It is red when
  no sync runs that `hw` can see: the indexer does not answer, or has read
  no block yet. It is yellow while a sync runs, the first one or one after a
  stop, with the share of the chain read:

  ```text
    Sync    : ━━━━━━━╸──────────────────────  25.0%, block 41620 of 166480
  ```

  It is green once the index has the node's chain and follows it. Without
  colours, the part read is a heavy line and the rest a light one. While the
  node downloads the chain, the indexer does not always say how far its index
  is: the bar is then empty, and says `runs, how far is not known`.
- **Health** is what the indexer says of itself: `follows the chain`, the
  text of each check that does not pass, such as how far the first sync is,
  or why it does not answer.
- **Service** is the state of its service. When the service failed, the last
  lines of its journal follow, which say why and what to do.
- **Asked** says whether `hw` asks this indexer about the network, or which
  server it asks.
- **Refused**, when there is one, counts the addresses that the indexer
  refuses until a new first sync.

## `hw resyncindexer`

`hw resyncindexer` has the indexer of a network read the whole chain again,
for every account: its node deletes its blocks and downloads them again. It
takes as long as the first sync, and `hw` cannot sync the network with the
indexer until it ends. It asks first, and `--yes` answers yes. It then
starts the service again. Without systemd, start your `hw runindexer` again:
the new first sync begins at its next start.

Run it when [`indexerstatus`](#hw-indexerstatus) counts refused addresses, or
when the last lines of a failed service ask for it.

## `hw deleteindexer`

`hw deleteindexer` deletes the indexer of a network: its service, its index
and the blocks of its node, in `~/.hw/indexer/NET`. It asks first, with the
size of the folder, and `--yes` answers yes. The programs of the nodes in
`~/.hw/indexer/programs` stay, for the other networks. It refuses while a
`hw runindexer` that you started runs.

It changes no setting. When `host-NET` is `local`, `hw` still asks the indexer,
which no longer answers. Give the network a server with
[`setconfig --host`](wallets-and-portfolios.md#hw-setconfig).

## `hw runindexer`

`hw runindexer` runs the indexer of a network in the foreground, until
SIGTERM or Ctrl-C stops it: it starts the node, follows the chain, and
answers `hw`. Its lines go to stderr, which the journal of systemd keeps for
the service. On a stop, it stops its node first.

The service of [`startindexer`](#hw-startindexer) runs it. Run it yourself
only on a computer without systemd of the user. It holds no database of `hw`,
so the other commands run beside it. It reads the accounts at each start.

It ends with exit code 0 when a signal stopped it, and 1 on a failure. It
ends with 2 when the indexer stopped on a failure that comes again at each
start, until you act: its last line says what to do. The service does not
start it again after a 2.
