# Haskoin Wallet desktop design

The [desktop app](README.md) supports local reads, manual sync, receiving payments and record edits.
[Prototype 3](prototype3/README.md) is the visual reference. Each prototype
keeps its own demonstration data. The application uses the JSON answers of
`hw` and has no dependency on the prototypes.

## What the GUI is

The GUI is a desktop app for Linux. It does what the command line of `hw`
does, for people who prefer windows to a terminal. It uses the same words as
`hw` (portfolio, wallet, tag, contact, pending transaction, short id,
incoming, outgoing), so that the manual, the command line and the GUI agree.

It runs on Linux only: `hw` builds only on Unix, and the GUI needs `hw`.

## Language and toolkit

Keep the wallet in Haskell and build the desktop client in Rust with
[gtk4-rs](https://gtk-rs.org/) and libadwaita. The two programs can evolve
and build independently. A change to haskoin-core reaches the GUI only if
it affects the observable behaviour of `hw`.

Rust gives the desktop code typed messages, GTK list models and typed
JSON decoding with Serde. Haskell already holds the wallet rules and their
tests. Linking directly to the library would tie the GUI to its internal
types and require a second path through command validation. The extra cost
of this choice is a Rust toolchain, separate checks and an explicit
agreement on JSON fields and errors.

## The boundary with hw

```
GTK window  →  application state  →  hw-client  →  hw --json
            ←  complete result    ←  typed data ←  stdout and exit status
```

The GUI is a thin client. Only `hw` opens the wallet database, handles
keys and contacts services. It decides spendability, transaction order,
running balances and payment rules. If a screen needs a wallet operation
or calculation that `hw` lacks, add it to `hw` and expose it through JSON.
The desktop app owns presentation, search, row selection and navigation.
Amounts stay in integer satoshis until display. No screen calculates a
balance from the transactions that happen to match a search.

### Portfolio selection

The GUI owns its selection. A terminal switch during a read or while a
form is open must leave the app on the chosen portfolio. Each scoped
command carries [`--in-wallet FINGERPRINT --in-portfolio INDEX`](../docs/scripts.md#the-portfolio-a-program-names)
and `--json`. Only `hw` decides whether the command can use that portfolio.
Never retry a refusal without the options.

The [desktop preference](wallet/src/application/portfolio.rs) stores
the fingerprint and portfolio index in a private file under
`$XDG_STATE_HOME/haskoin-wallet` (normally `~/.local/state/haskoin-wallet`).
The filename includes a digest of the resolved database path so different
data locations have separate preferences. On first use take the active
row of `portfolios`. Resolve the saved pair in every fresh listing.
Use the current wallet number to validate numeric responses. If the pair
disappears, show the available choices and leave all rows unselected.
A replacement wallet can reuse a number.

A successful choice opens the new overview. A failed read keeps the last
page and its selection together. Discard results from superseded requests.
For `unknownportfolio`, refresh the list once. For `notinportfolio`, show
the explanation from `hw`. A refused report never retries its export.

### Running hw

The client starts commands directly with separate arguments. It closes
standard input for local reads. It checks the exit status, response type, required fields
and requested scope. On exit 1, the [failure decoder](hw-client/src/failure.rs)
reads the [reason](../docs/scripts.md#the-reason-of-a-failure) in an error
reply. Only a recognized reason selects a recovery action. The screen
shows the validated explanation as plain text, even for an unknown or
absent reason. Diagnostics omit the explanation and raw process output.
If the command fails before writing JSON, the app gives a process error.

The current reader accepts only complete successful reads. A sync can
commit some of its work and exit with an error. Handle its final answer
separately from local reads.

## Manual sync

The Sync button beside the unit selector starts one
[background sync](wallet/src/screens/sync/run.rs) for all portfolios.
Stop takes its place during the run. The Sync tooltip explains that a
pending payment can be sent again. The [footer](wallet/src/screens/sync/status.rs)
stays in place as the user browses. Progress temporarily replaces the wallet label. The
result appears beside Details so the wallet label can follow the selected
portfolio even while the previous report is available. After a full
sync the footer updates the elapsed time once a minute without polling
`hw`. It measures the end of that run in this window. The saved times
in the overview belong to individual networks and portfolios. Only an
address scan question opens a dialog automatically. A worker starts
[`hw sync --json --events`](../docs/scripts.md#the-events-of-a-sync).
The [client](hw-client/src/sync/process.rs) drains stdout and stderr on
separate threads so a full pipe cannot stall the other one. It passes
validated events to GTK. A count belongs to one step on one network or
portfolio. The scan question supplies its own count because the last
progress update can lag behind.

Only an explicit choice answers the current question. The client checks
the question ID and writes one reply to stdin. Closing the question ends
input. Stop requests SIGTERM and the worker waits for exit. An unsupported
question closes input and reports an error without exposing raw output.

The [sync decoder](hw-client/src/sync.rs) reads the final stdout document
and the process exit status together. Exit 1 can carry either a command
error or a sync result with failed networks. Keep each successful row by
wallet, portfolio and network. The server can fail on a later portfolio
of the same network. A skipped network has no configured server and does
not count as a failure.

The [results dialog](wallet/src/screens/sync.rs) distinguishes a
transaction the server refused to publish again from one sent again
that the server has yet to list. Neither case triggers a retry.
The dialog describes this run only. After the process exits, read the
wallet again even if the user stopped the sync. An interruption can
occur after a commit or after a pending transaction was sent again.

## Application structure

- [hw-client](hw-client/src/lib.rs) has no GTK dependency. Its blocking
  methods own the command arguments and response validation. The wire
  types consume just the fields the desktop app needs.
- [State](wallet/src/state.rs) accepts messages and decides when to read
  or redraw. A request describes the wallet, portfolio and network to read.
- [The window](wallet/src/application.rs) runs page requests one at a
  time on a worker. Monthly activity loads independently. The window
  applies both results on the GTK thread. A failed page refresh
  preserves the previous view and shows a warning. A successful refresh
  replaces the portfolio data and the active page together. Reuse the
  navigation and chooser when the overview, page and network are unchanged.
  Block input during a save without dimming the whole page. Delay the
  spinner so a short write and refresh do not flash it on screen.
- [Screens](wallet/src/screens/) render the state. The overview keeps
  networks separate. Transactions, coins and addresses share a searchable
  GTK column view and a fixed 340sp inspector. In a narrow window the inspector and navigation
  slide over the page. Keyboard shortcuts and the unit selector remain
  available. [Formatting](wallet/src/format.rs) is independent of GTK.

## Record edits

The [inline editor](wallet/src/screens/edit/inline.rs) belongs to one
register. The [pencil](wallet/src/screens/edit/inline/name.rs) edits an
address or transaction label in the selected portfolio. It can also edit
a contact label or a shared tag name without a portfolio.
Each selection builds controls for that exact record and discards any
previous draft. Closing the panel or leaving Summary cancels the draft.
Escape cancels the open edit before it closes the inspector. Only the
record's own tags get removal controls. Disable competing label and tag
controls while a draft is open. Keep the tag section under the heading
and status, before the QR code, manual lock or other details.

[Related tags](wallet/src/screens/ledger/inspector/source.rs) link to
their source by network and full address. Only link wallet addresses in
the current portfolio. Resolve the selection against the new listing,
including the change chain. If the source disappeared, keep the existing
view and show the error. The link sets the selection once so a later
refresh can follow the user’s current row.

[Coin and tag settings](wallet/src/screens/edit/inline/settings.rs) use
the same switch and inline confirmation. Keep the saved setting visible
until refresh. A tag lock can affect all wallets. A manual lock targets
one output in the selected portfolio and network. Choosing a different
tag colour saves immediately. Disable both settings during a rename so a
second write cannot discard the draft.

Window actions can open [dialogs](wallet/src/screens/edit.rs) for contact
and tag creation or deletion. They cannot submit an edit. A deletion gets
`--yes` only after confirmation. Disable edits while reading, syncing,
saving or showing stale data after a failed read. Start one worker per
submission and keep any notices visible across the resulting refresh.

The [client](hw-client/src/edit.rs) uses full addresses, outpoints and
transaction hashes. A pending payment uses its unsigned hash. Address and
coin edits specify the network. Transaction labels and tags are shared,
so `hw` rejects a network option. Check every returned view against the
selected portfolio and require the requested network among them.

Tag settings and the address book use database-wide commands. Get the
available networks for a new contact from `showconfig --host`, even with
no portfolio. A wallet can acquire a contact address while the editor is
open. Always use `--contact` on `label`, `tag` and `untag` with the
contact’s network and full address. Check both and the requested label
or tag change in the reply. Never retry without `--contact`, which could
change the wallet address.

The [inline suggestions](wallet/src/screens/edit/suggestions.rs) and
[directory picker](wallet/src/screens/edit/picker.rs) include unused tags.
**Set up tag** reuses the open directory. **Add tag** and **New contact**
read `tags --json` on demand. The reply updates choices and colours while
preserving typed text. A failed lookup leaves manual entry available.
Keep names as plain data for searches and commands. Choosing a locking
tag on an address requires a separate confirmation.

The network listings give no lock setting for individual address tags.
Read the tag directory once per page when any address has tags. Mark
known locks on address tags in the address, coin and transaction panels.
A failed lookup leaves the lock unknown. On removal, check the directory again
because a terminal command can change a lock while the panel is open.
Only a known non-locking address tag can skip confirmation. A missing
tag or failed lookup leaves the address usable and requires confirmation.
The check and `untag` are separate commands, so another process can still
change a lock between them. Transaction tags never lock coins.

Pass user text as separate arguments after `--`. Display notices from a
successful edit as plain text. A tag lock can stop a pending payment and
`hw` reports that on stderr. A missing or mismatched reply leaves the
outcome uncertain. Never repeat the write. Refresh after each attempt to
replace the portfolio figures and active page together. Other listings
are read on demand and a fresh snapshot invalidates the monthly cache.

## Report files

Opening [Reports](wallet/src/screens/reports/) reads the selected portfolio
and available tags. Refresh restores a tag by name. A missing tag requires
a new selection because defaulting to all records could disclose unrelated
activity. The PDF commands name both wallet and portfolio explicitly.
Only the full account statement includes running balances. The form and
preview identify a filtered export as a transaction statement because
the selected payments alone cannot explain the portfolio balance.
The journal and spreadsheet commands cover the entire database.

Preview runs one export in a private directory on a worker. The
[client](hw-client/src/report.rs) checks the exit status, the file reply,
the requested path and the presence of a regular file. The viewers render
one PDF page at a time, read a bounded journal excerpt or stream worksheet
cells from the generated file. Only `hw` filters the records and computes
the statement. Save As creates a new file exclusively and copies the
original bytes. Repeating the command could change the statement after
the user reviewed it. The temporary directory belongs to the preview and
any worker still reading it.

## Current read path

Read the unit and server settings with `showconfig --unit --host`,
then read `portfolios`. Retain
only the names of offline networks from the server settings. If a network
becomes hidden during a listing, reload the overview once.
Treat an empty wallet, a network that has never
synced and a known zero balance as distinct states. A user can open the
ledger or coin list for a synced network of the selected portfolio. Issued
addresses are also available before the first sync.
Refresh repeats the reads for the current page. No sync runs automatically.

Show `portfolios` → `networks[].lastsync` in the expanded network details.
Keep the completion time and the block header time separate. The computer
clock can be wrong, so either can come first. A null value means this
portfolio has never synced on that network. Read each portfolio again
after sync, since one can succeed and another fail on the same network.
These values describe the saved wallet. Only `hw` supplies confirmation
counts, and local reads cannot establish the current server tip.

On an initialized wallet in WAL mode, the GUI's read commands can run
while `hw sync` waits for a server. Each command sees the last committed
state. Sync commits once for all networks near the end. Refresh after
the terminal command exits. The GUI refreshes after its own sync. If a
page read is still running, its result may be stale. Discard it and repeat
the request with the same navigation target. Drop pending chart reads
from the previous snapshot. Keep Sync unavailable until the refresh ends.
Startup work such as preparing a restored database can still require the
write lock. Keep the previous view on a failed refresh.

The overview reads `balances` for the selected portfolio if any network has
synced. A synced network with no coins can be absent from this listing.
The [client](hw-client/src/holdings.rs) checks that the lock categories
sum to the unspendable amount. The app checks total and spendable amounts
against `portfolios` before showing the breakdown.

For [overview activity](wallet/src/state/activity.rs), read the first six
`txs` rows with `--max 6` on each visible, synced network. A single limit
across networks could leave out a quieter chain. Skip dead rows and merge
the heads of the lists by UTC time, keeping each ledger in wallet order.
Ties follow portfolio order. Missing times sort after known times on other
chains. Display at most six movements. Count untagged rows only in this
preview. Keep only the selected portfolio’s pending rows on these networks.
If activity is unavailable, show a warning alongside the verified balances.
A different GUI selection or a change in pending payments invalidates the read.

The **Needs attention** heading controls the visibility of pending payments
and untagged links together. Hide the heading too when there are no items.
Only a user action saves `expanded` or `collapsed` to
`$XDG_STATE_HOME/haskoin-wallet/needs-attention` (normally under
`~/.local/state`). The file contains no wallet identifiers. The window
keeps the choice across redraws even if the directory is read-only.

Resolve each link by network and full transaction ID or unsigned hash
after reading the ledger again. Use a fresh register so a previous search
cannot hide the target. For an untagged link, find the row within the
same filter that the register will apply. If the payment disappeared or
gained a tag, keep the overview visible and ask for a refresh.

### Monthly activity

The overview paints balances and recent transactions first. A frame
callback queues the [monthly read](wallet/src/state/monthly.rs) on a
worker after that paint. The [client](hw-client/src/monthly.rs) requests
monthly figures with one scoped `hw activity` call.
It checks the wallet and portfolio in every group and keeps only visible,
synced networks. A synced network without a transaction row has no group.
An explicit unsynced group for an expected synced network invalidates the
read. A failed read leaves the rest of the overview usable.

The [chart](wallet/src/screens/overview/monthly.rs) fills its own place
below the recent transactions. A unit change reuses the same read.
A successful refresh or navigation drops the previous page's cache, so
a late result cannot replace newer figures. Each command sees a separate
snapshot. Refresh after a terminal sync.

`hw` supplies six local calendar months, oldest first, using the same
block boundaries as the portfolio's account statement. The GUI does no
grouping by transaction time and never opens a report for the chart.
Outgoing includes fees. Payments between portfolios use each side's
statement. **View figures** shows the same data newest first.

Keep a partial month's figures and mark the cutoff day. Leave later
months blank with a dash. A quiet month has known zero flows. Show the
signed amount and count of excluded unconfirmed transactions separately.
In **View figures**, the balance line steps on local days with a change,
from the first point through the portfolio's own last sync on that
network. Omit the line when there are no points.

### Contacts and tags

Read [the directories](hw-client/src/directory.rs) on demand with
`contacts --json` and `tags --json`. Both belong to the database and
can exist before the first portfolio. Preserve the order from `hw`,
including network groups. Show the holder returned in `ownaddress` even
if another portfolio holds the address. Use the tag counts and lock
setting as supplied. A directory read requires no transaction history.

The [directory views](wallet/src/screens/ledger/directory.rs) share the
register, keyboard controls and inspector layout with the network lists.
Restore the selected contact by network and address, and a tag by name.
After a confirmed rename, follow the new name through sorting. If a filter
hides it, keep the narrow inspector closed to avoid showing a different tag.
Offer activity links only for synced networks of the selected portfolio.
Read the requested ledger afresh and check the selected portfolio as for
an overview link. A contact link matches a full address in the contact
map, inputs or wallet outputs. It also checks other outputs for payments
other than receipts. On a receipt those may be the payer's change or
payments to unrelated recipients. A tag link matches the name in the transaction,
contact or address tags of a row. Each matching row contributes once to
the usual ledger totals, even when the tag occurs in several places.
Keep this filter separate from the narrower tag menu and show it until
the user clears it. A refresh with no matches must keep the filter.

### Receiving addresses

The [receiving controls](wallet/src/screens/ledger/addresses/receive.rs)
use the portfolio and network of the open Addresses page. An unsynced
network opens this page even when no address has been issued. A single
account or an explicit type filter determines the type. With both types
visible, offer an inline choice. Read the default type only when this
choice opens. Require an explicit selection if that read fails.

The [write](wallet/src/application/receive.rs) runs `receive` once. Block
input and clear the previous QR code through the write and refresh.
Select the returned address by its full text, account type and index.
Another process can issue a newer address before the read finishes.
If the new address is missing, show the confirmed address in a notice.
If the outcome is uncertain, leave the selection empty and warn the user.
Never retry the write automatically.

### Network listings

Opening **Coins** reads `coins --network NET` in wallet order. Check the
count, total and spendable amount against the network. Filter by the
reported lock and spendability. A pending spend and a pending replacement
share a balance category. Resolve `lockedby` only among pending rows of
this portfolio and network, using the transaction ID or unsigned hash.
If the payment has gone, keep the old page with a warning.

Show **Manual lock** after the status and address tags. A manual lock can coexist
with a tag lock. Removing the manual lock can reveal the tag lock on
refresh. Hide the switch for pending spends, replacements and tokens.

Opening **Addresses** reads `addresses --network NET` once for receiving
and once with `--change`. The [client](hw-client/src/addresses.rs) checks
the portfolio, network, account type and chain for every group. The
[page](wallet/src/state/addresses.rs) publishes both lists together so
switching chains is local. Check their combined total and spendable
amount against the network. The store supplies the confirmation amounts
separately. Before the first sync, ignore the zero placeholders in JSON.

Sort each chain by creation time across account types so a new address
appears at the top even when its account comes last in the reply. The
timestamps have one-second precision. Break ties by account type, then
by descending address index. Keep the type and usage filters local.

The [address list](wallet/src/screens/ledger/addresses.rs) follows the
CLI in using the transaction count for usage. A spent address can have
zero balance. Restore selection by the full address within the network
because different accounts can share the same relative path. Generate
the QR code locally from the same text used for Copy, only for the
selected row. Browsing and copying never issue an address.

Keep only the active listing in memory after a successful tab switch.
Restore coin selection by the full transaction ID and output index on
refresh or a unit change. The short ID is for display and search.
If the same record remains selected, pin the open narrow inspector during
the first layout so it stays visible without a second slide-in animation.

Read `txs` and `pendingtxs` for one portfolio and network. Reject any
row with a different wallet number, portfolio number or network. Show pending entries first and preserve the order
within each listing. Match pending rows by unsigned hash across signing.
Once the payment enters history, follow its signed transaction ID. A
selected history row stays in history even if a pending row shares its ID.
Reveal the selection once the new table has a viewport.

Use one [description](wallet/src/screens/ledger/record.rs) for Overview,
the ledger, the inspector and the search index. A receipt can name its
single receiving address even if the sender paid other recipients. For
an outgoing payment, show the contact only when every other output is
known change. Keep this display name separate from the transaction label
so the editor never saves a suggested name as a side effect.

The [balance strip](wallet/src/screens/ledger/balance.rs) uses the network
figures from the portfolio read. Search and filters change only the rows
and their totals. Independent height and width breakpoints let the strip
and inspector fold separately.

For both the overview and the ledger, compare the scoped `pendingtxs`
rows before and after reading history. If a sync moves a payment to
history between commands, the older history and the newer pending list
can both omit it. Reject the read if the lists of pending payments differ.
This costs one extra pending listing and avoids reloading the full history.

Validate the scope of each returned group. A synced network with no history can return no groups. Reject
a history group marked unsynced, since its balance is unknown.
These checks cannot detect every intervening write. A coherent snapshot across all
reads would require support in `hw`.

Load the complete ledger for one network. GTK reuses cells as the table
scrolls. Decode the history directly into typed rows and check the response
type before publishing them. The type can come last in the JSON. Waiting
for it in a tagged enum would buffer a second representation of every row.

With 25,000 synthetic transactions and a 40 MiB response, the debug GUI
took 2.34 seconds through first paint on both open and refresh. Its peak
memory was 192 MiB on open and 300 MiB through refresh while retaining
the old view. These are medians of three offline runs on private Wayland
with Cairo. Measured separately, `hw txs` took 1.45 seconds and peaked
at 170 MiB. Keep one history read. Independent pages can see different database
states. Any future paging must preserve selection, search scope, totals
and running balances. Mark partial coverage explicitly.

The [filters](wallet/src/screens/ledger/filters.rs) combine a transaction
category, an exact tag and search words locally. Transaction and contact
tags follow Prototype 3 and the CLI’s rule for `--untagged`. The GUI’s
combined tag menu differs from the CLI’s separate `--tag` and
`--address-tag` options. Address tags on our own coins are outside its scope.

The [totals](wallet/src/screens/ledger/totals.rs) use the signed portfolio
amounts for the visible rows. Separate posted and pending sums avoid
counting a proposed replacement as an additional expense. Dead rows
are excluded from both. The sums use 128-bit integer satoshis since a
portfolio can move the same funds many times. Filtering preserves each
row’s original running balance and order.

The [inspector](wallet/src/screens/ledger/inspector/) uses one display
order for the summary and the full output list. The signed ledger amount
comes directly from `hw`. Address totals can include money from other
inputs. The JSON preserves order only among payments to the same address.
Use `myoutputs[address].change` from `hw` to distinguish a destination
from money returned to this portfolio. Show the returned amount separately
in Summary. A missing flag leaves ambiguous outputs grouped by ownership.
Reject a non-boolean flag. Neither the address chain nor `changeinfee`
identifies a change output.

## Backend work for later milestones

The current reader can use serial commands while the wallet dependencies
change. The following items concern future screens and interactive work.

1. **Questions and progress outside manual sync.** Recovery, payment
   questions and sync after sending still need support in `hw`. For example,
   `bumpfee` can ask which recipient pays the fee alone.
2. **The JSON answers as a public interface.** The GUI depends on the JSON
   answers, so a change to one can break it. They need a written description
   and a rule for changes. Before the release of 0.10, the JSON words can
   still change freely.
3. **A command that waits for a change** (`hw wait --json`, see [How the GUI
   learns that the wallet changed](#how-the-gui-learns-that-the-wallet-changed)),
   and the route of haskoin-indexer behind it. It must release the database
   write lock while it waits so that a sync can run beside it.
   When it ends without a change, its answer says why: the indexer
   stopped, does not answer, or is still in its first sync, whose progress
   `hw indexerstatus` gives. The GUI then knows whether to wait again, to
   show the progress or to show an error.

The current GUI accepts no secrets. Future signing work must keep secrets
out of arguments and logs and use the standard input of `hw`.

## How the GUI learns that the wallet changed

`hw` runs, answers and exits, so it always reads the state of the moment.
The GUI stays open. In a later milestone it should learn that a payment came in, without a sync
every few seconds.

The planned behaviour is as follows.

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

- The final name and application ID. The app uses `com.haskoin.Wallet`. The prototypes use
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
