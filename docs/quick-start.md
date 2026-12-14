# Quick start

This page is part of the [manual of `hw`](README.md).

Read [Keep your funds safe](keep-your-funds-safe.md#keep-your-funds-safe) before you put real funds in
the wallet.

The examples of this manual write `ADDRESS`, `NOSIGHASH`, `TXID`, `HASH` and
`TXHASH` where you put your own values.

## Set up `hw`

The first time, run `hw` alone, without a command. It asks a few questions,
and explains each one before it asks:

```console
$ hw
Welcome to hw.
hw has no configuration file yet. A few questions set it up, and you can change
every answer later.

1. Which networks do you work with?

   A wallet of hw has accounts on eight networks: Bitcoin, Bitcoin Cash, and
   three test networks of each. hw shows the networks you check here, and hides
   the others. A hidden network is left out of every answer, no command can name
   it, and hw asks no server about it. It is not lost: you can show it later.

  > [x] btc       Bitcoin
    [x] bch       Bitcoin Cash
    [ ] btctest   Bitcoin, test network 3 (deprecated)
    [ ] btctest4  Bitcoin, test network 4
    [ ] btcreg    Bitcoin, a test chain of your own
    [ ] bchtest3  Bitcoin Cash, test network 3
    [ ] bchtest4  Bitcoin Cash, test network 4
    [ ] bchreg    Bitcoin Cash, a test chain of your own

   Up and Down move. Space checks or unchecks. Enter confirms. Escape cancels.
```

The arrow keys move the `>`. Space checks or unchecks the network under it,
and Enter confirms. Escape leaves the setup, and nothing is written. The next
four questions are lists: move to a row and press Enter. The questions after
them, if any, are lines to type.

| Question | What it sets | If you only press Enter |
|---|---|---|
| Which networks do you work with? | The [networks `hw` shows](wallets-and-portfolios.md#shown-and-hidden-networks) | `btc` and `bch` |
| Which network is the default? | The network that a command uses when you give no `--network` | `btc` |
| Which type of address is the default? | The type of address that a command uses when you give no `--type` | `bip44` |
| Should `hw` keep a journal for ledger, the accounting program? | Whether `hw` keeps a [journal of your transactions](the-wallet.md#a-journal-kept-up-to-date) up to date | `no` |
| Where does `hw` learn about the chain? | The [server of each network](configuration.md#a-server-for-each-network) you chose: the indexer of `hw`, or servers that you name | The indexer |

With one network checked, `hw` does not ask the second question: that network
is the only default there can be. `hw` says so in place of the question, and
writes the network as the default in the file:

```console
2. Which network is the default?

   btc, the only network hw shows.
```

The fourth question is for people who keep accounts. [ledger] is a free
command-line accounting program. It keeps double-entry books in a text file,
the journal. Its reports say what each account holds, what you earned and
what you spent. If you answer `yes`, `hw` writes your transactions to such a
journal and keeps it up to date. Answer `no` if you are not sure.
[`setconfig --journal`](wallets-and-portfolios.md#hw-setconfig) turns the journal on later.

The fifth question asks where `hw` learns about the chain. Whoever answers
`hw` sees your addresses: so `hw` asks you, and has no server of its own
choice.

```console
5. Where does hw learn about the chain?

   hw asks which transactions paid your addresses, and sends your transactions
   through what it asks. hw can run an indexer on this computer: a node of the
   network, and an index of your accounts that no other server sees. Its node
   first downloads the whole chain, which takes hours, or days on a slow
   computer or line, and needs room on the drive: 22 GB for the node and 9 GB
   for the index on btc. hw startindexer starts it, once you have a wallet, and
   it then runs in the background. Or hw asks servers that you name, such as the
   public server, which then see the addresses of your wallet. A sync works at
   once with them. The indexer does not run on btctest and bchtest3, which take
   a server either way.

  > indexer  An indexer that hw runs on this computer
    servers  Servers that you name

   Up and Down move. Enter confirms. Escape cancels.
```

Press Enter for the [indexer](indexer.md#the-indexer). With `servers`, a line
to type follows for each network you chose. Enter there takes the public
server, which is between the brackets. Type the address of your own
haskoin-store if you run one, `local` for the indexer, or `offline` for no
server. The public server has `btc`, `bch`, `btctest4` and `bchtest4`. For
another network, the brackets hold `offline`. A network you did not choose
gets no question: it stays hidden.

`hw` then writes your answers to its configuration file, and says so. Here
the answer to the third question was `bip84`:

```console
hw is set up. Your settings were written to /home/you/.hw/config.toml
default-network: btc
default-type   : bip84
journal        : false
host-btc       : local
host-bch       : local

To change them later, run hw setconfig, or edit that file. It lists every
setting of hw, with its default.

Next, create a wallet, with a new mnemonic to write down:
  hw newportfolio
Or create the wallet of a mnemonic you have already:
  hw newportfolio --existing
Then start the indexer of btc, which downloads its chain:
  hw startindexer --network btc
Then start the indexer of bch, which downloads its chain:
  hw startindexer --network bch
To see what else hw does:
  hw --help
```

Nothing here is final. [`setconfig`](wallets-and-portfolios.md#hw-setconfig) changes each answer
later: run it without an option, and it asks about every setting of `hw` in
the same way. [The setup](configuration.md#the-setup) says more about the questions.

The last lines say what to run next. `hw` has no wallet yet, and
[`newportfolio`](wallets-and-portfolios.md#hw-newportfolio) creates one.
[A first payment](#a-first-payment) starts there. Then
[`startindexer`](indexer.md#hw-startindexer) starts the indexer of each
network. `hw sync` works once its first sync ends.

Until `hw` is set up, it refuses every command, and options alone such as
`hw --json`:

```console
$ hw portfolios
hw is not set up yet: there is no configuration file at
/home/you/.hw/config.toml. Run hw without a command to set it up.
```

## A first payment

```console
hw newportfolio                             # write the words down
hw startindexer                             # with the indexer; sync works once its first sync ends
hw receive --label "first deposit"          # give this address to the payer
hw sync                                     # once the payment is sent
hw preparetx ADDRESS:0.0005 --fee-rate median
hw signtx NOSIGHASH                         # type the mnemonic
hw broadcast TXID                           # the txid signtx shows; answer y
```

`newportfolio` first asks for a passphrase for the new wallet. Press Enter for
a wallet without one. [`newportfolio`](wallets-and-portfolios.md#hw-newportfolio) says what a
passphrase changes. It then makes a mnemonic, shows it once, and creates
`wallet0` with its `portfolio0`. It also names a PDF file it wrote: a
[sheet to print](wallets-and-portfolios.md#hw-mnemonicsheet), with a numbered line for each word, to
write the mnemonic on. This is the first portfolio of the database, so it
becomes the active portfolio, and every command above works in it. The portfolio has an
account for every network and for both types of address from the start, so
there is no account to create. If you only pressed Enter at each question of
the setup, `receive` gives a legacy address on Bitcoin. Two options ask for
another kind of address. `setconfig` changes the kind of address that
`receive` gives without them:

```console
hw receive --type bip84                     # a native SegWit address, for lower fees
hw receive --network bch                    # an address on Bitcoin Cash
hw setconfig --type bip84                  # native SegWit from now on
```

[Where a command works](wallets-and-portfolios.md#where-a-command-works) explains wallets, portfolios,
the active portfolio and these options.

`preparetx` prints the nosigHash of the new transaction, and the commands to
run next. A nosigHash is a hash of the transaction without its signatures. It
names the transaction until it is signed. `signtx` then prints its txid, the id
the network knows it by, and `pendingtxs` shows the txid from then on. The
commands take either hash, in full or by its [short id](command-line.md#short-ids): its first
8 digits. The listings show the short id, and so do the next steps that a
command suggests.

[`send`](payments.md#hw-send) does the three steps of the payment in one command. It
shows the transaction, asks for the mnemonic, and sends the payment:

```console
hw send ADDRESS:0.0005 --fee-rate median    # check the payment, type the mnemonic
```

It makes the same payment as the three commands. The command that sends a
payment, `broadcast` or `send`, syncs the wallet afterwards: the payment is in
the history at once, and its change is there for the next payment. It asks for the mnemonic on
the online computer, so it is not for funds whose mnemonic you keep offline.
[`sendall`](payments.md#hw-sendall) sends every coin of the portfolio in one command, the
same way.

## Signing on an offline computer

1. On the offline computer, create the wallet and export its public keys. In
   its [setup](#set-up-hw), answer `servers`, then `offline` for the server of
   each network: the offline computer asks no server.

   ```console
   hw newportfolio --dice
   hw exportwallet wallet.jsonl
   ```

   To put `hw` on the offline computer without the libraries it loads, see
   [An `hw` for another computer](install.md#an-hw-for-another-computer).

2. On the online computer, import the wallet and prepare a payment to a file:

   ```console
   hw importwallet wallet.jsonl
   hw sync
   hw preparetx ADDRESS:0.01 --fee-rate median --output unsigned.psbt
   ```

3. Back on the offline computer, check the transaction and sign it:

   ```console
   hw show unsigned.psbt
   hw signtx --input unsigned.psbt --output signed.psbt
   ```

4. On the online computer, send it:

   ```console
   hw broadcast --input signed.psbt
   ```

The file of `exportwallet` holds public keys and no private key. The online
computer can then give out addresses, watch the funds and prepare payments,
and it never sees the mnemonic.

Each computer keeps its own [active portfolio](wallets-and-portfolios.md#the-active-portfolio). On
both, the first portfolio created becomes the active one, so both work in
`portfolio0`. `signtx` works whichever portfolio is active. It finds the
portfolio from the transaction.

A hardware wallet, or another wallet with the keys, can sign the file in place
of the offline computer. See [Transaction files](transaction-files.md#transaction-files).

### Check an address before you give it out

An online computer that was tampered with can show an address of the attacker
in place of an address of the wallet. The offline computer holds the same
portfolio and derives the same addresses, without the mnemonic. The offline
computer did not give the address out itself, so it shows the address cut:
its two ends, with a dot for each character of its middle. Compare the two
ends with the address that the online computer shows.

```console
hw receive                                  # on the online computer: bip44/0/7 and the address
hw show bip44/0/7                           # on the offline computer: the same ends?
```

Give `show` the path as `receive` printed it, with its type: `bip44/0/7`, or
`bip84/0/7` for an address of `receive --type bip84`. The type names the
account, since each account of a network has an address at `/0/7`. If you
gave `receive` a `--network`, give `show` the same one. Both computers must
also have the same portfolio active, since each command works in the active
portfolio. On each computer, `portfolios` marks it with a `*`.

Give the path, and not the address. A computer holds the addresses that it
generated itself, and the offline computer generated none. So `show ADDRESS`
refuses the address there, although it is an address of the wallet, and says
to give its path.

The ends are enough, since nobody can make another address with the same ends
as long as these. `hw` hides the middle so that nobody pays an address that the
wallet never gave out. See [`show`](addresses.md#hw-show).

[ledger]: https://ledger-cli.org/
