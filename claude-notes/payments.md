# Payments and pending transactions

Building a payment (preparetx, send, sendall, bumpfee), keeping it as a
pending transaction, its change address and the coins it holds. Sending it:
`sending.md`.

## The change address

- No row says that a change address is taken. `changeAddress` in
  `Database/PendingTx.hs` gives the lowest one with no transaction that no
  pending transaction pays: `insertPendingTx` takes it, `removePendingTx` frees it.
- A change address that a pending transaction pays needs its row:
  `nextChangeAddress` leaves out the held paths among the rows only, and
  then generates the next index without a look at them. For a file of
  another computer, `generatePaidAddresses` makes the row in `insertPendingTx`.
- `insertPendingTx` checks the coins spent, not their addresses: offline,
  with no coins, `importtx` stops at the coin. The "replaces" field of a file
  is checked by `replacedBy` at each import and sending (`notReplaced`).

## What a pending transaction holds

- The coins, in `Database/PendingTx.hs`: `pendingHolds` gives each with its
  holder, the transaction that spends it or that replaces its payment
  (`replacedOutpoints`), `pendingHolders` with every holder. `Spending` of
  `Database/Coin.hs` keeps the map: a view reads `holderOf` there.
- A new pending transaction that spends such a coin: `heldCoinRefusal`, from
  `insertPendingTx`. A pending transaction is named by `pendingShortId`: the
  start of its nosigHash, and of its txid once it is signed. A test that
  signs first takes the txid for the message.

## The selection of the coins

- A search of `Tx/CoinSelection.hs` goes up to 100000 steps, so a step must
  cost the same whatever the coins taken: it keeps their sums (`Taken`, and
  `SizeTally` of `Tx/Size.hs`). `txSize` walks every input: never in a step.
- `preparetx` slow on a large wallet: time its steps before a guess. Reading
  1000 coins takes 0.3 s (`fetchWalletCoins`, a query for each path).

## An address paid in several outputs

- The refusals are `checkPaidOnce` and `checkChangeApart` of
  `Tx/Recipient.hs`. The first runs when the recipients are read, before the
  fee question. The second runs after `buildTxSignData`, on `changePaid` of
  `PreparedPayment`: only the build knows whether there is change.
- `bumpPlan` of `Tx/BumpFee.hs` gives each transaction it replaces one change
  output, by `changeAmong` of `Tx/Change.hs`, the rule of the views too. The
  other outputs to the portfolio are payments it keeps, and so is every
  output of `summaryRepeatedOutputs`.

## The address of a recipient

- An address of somebody else (a recipient, a `--sweep-to`, a new contact)
  is read by `PayeeAddress.hs`: on a Bitcoin Cash network the CashAddr form
  alone. `readRecipients` and `readPayments` of `Tx/Recipient.hs` refuse every
  legacy recipient in one answer. A new place that pays or records calls it.
- An address that names what hw has is read in either form, with
  `textToAddr`: `recipientAddress` (the place of a sweep), `--spend-from`,
  `--sweep-from`, the lookups of the address book.

## Between the build and the keeping

- A question about the transaction a payment builds: ask between the build
  and `keepPreparedLeaving`, which writes the `--output` file. `txInfoOf pool
  tsd` gives its summary, with the tags of its addresses, before anything is
  kept, as `confirmMixing` in `Commands/Payment.hs` does.
- `storePrepared` in `Commands/Payment.hs` keeps a transaction just prepared
  among the pending ones and writes the `--output` file. `keepPreparedLeaving`
  and `cmdPrepareSweep` go through it.

## The coins a transaction leaves

- A reason is a `LeftReason` (`Database/Coin.hs`): `heldReason` gives it,
  `leftReasons` its order, `leftByChoice` whether a send-all counts it in a
  line or lists it. The heading comes from the command (`coinsListedOf`,
  `Cli/Command.hs`), not from the response: its JSON stays as it is.

## Tests

- A test that pays on bch writes the address with `cashTextOf` or
  `cashFixedTo` of `Workflow/TestUtils.hs`, and a regtest with `outsideAddress
  CHAIN`. A line with `--unit bch` and no `--network` pays on btc: `textOf`.
- A payment sent that a sync found in conflict and that still holds a coin:
  spend two coins, then `takingTx` a rival that spends one of them, as
  `beforeSyncSpec` in `Workflow/PaymentSpec.hs` does.
- A payment shuffles its outputs: a workflow test finds the change by its
  address among `inMempool`, as `changeOn` in `Workflow/BumpFeeSpec.hs` does.
