# Haskoin Wallet for Linux

The [desktop app](wallet/) remembers [your portfolio](#choose-a-portfolio). It shows
balances, monthly activity, issued addresses, unspent coins and the
transaction ledger, including pending payments. You can
[receive a payment](#receive-a-payment), [sync all wallets](#sync-all-wallets),
[edit records](#edit-records), [lock or unlock coins](#lock-or-unlock-coins)
and [preview and save reports](#preview-and-save-reports).
[Prototype 3](prototype3/README.md) is the visual reference. The prototypes
remain standalone demonstrations with invented data.

## Run the desktop app

Use Rust with the 2024 edition, Cargo, GTK 4.22 and libadwaita 1.9 or later,
including development headers and `pkg-config`. Build from this directory
with `cargo build --locked -p hw-gui`. Building and testing the Rust code
requires no Haskell toolchain.

The app starts `hw` from `PATH` with the environment it inherits. Use a
matching build of `hw` with [portfolio options](../docs/scripts.md#the-portfolio-a-program-names),
`--contact` on `label`, `tag` and `untag`, `sync --json --events` and
`lastsync` in `portfolios --json`.
Start with a fresh, isolated test home. This build
changed the database format to save the time of each successful sync.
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
  export XDG_STATE_HOME="$HOME/.local/state"
  mkdir -m 700 "$HOME/.hw"
  printf '%s\n' 'host-btc = "offline"' 'host-bch = "offline"' \
    'default-type = "bip84"' > "$HOME/.hw/config.toml"
  ./target/debug/hw-gui
)
```

## Start or refresh the wallet

If setup is missing, run `hw` without a command in a terminal in the same
home. Complete [setup](../docs/configuration.md#the-setup), then select
**Refresh**. If the configuration is invalid, correct the file named by
`hw` and refresh. **No portfolios yet** means the read succeeded.

If the database is busy, wait for the other command to finish and retry.
For an incompatible or damaged database, read the explanation from `hw`.
The app never attempts a repair. If a refresh fails, the last successful
view stays open. Select **Details** in the warning to read the explanation.

**Offline** means the network has no server configured. You can still
inspect local data, including addresses issued before the first sync.
To sync that network, configure its server in `hw` first.

## Choose a portfolio

On first use, the app opens the portfolio selected in the terminal.
To change portfolios, select the name in the header or a row under
**Portfolios** on the overview. The app opens the new overview and
remembers that choice for this wallet database. Switching in the app
leaves the terminal selection alone. Running `hw switch` in the terminal
also leaves the app on the portfolio you chose.

The app remembers the wallet fingerprint and portfolio number. If you
delete that portfolio, choose another one. A new wallet can have the
same wallet number. The app will ask you to choose again even then.

The choice applies to balances, monthly activity, transactions, coins,
address listings, address creation and PDF statements. The app checks
the selected portfolio when you edit a transaction, address or coin. Contacts, tag
settings, sync, the journal and the spreadsheet cover all portfolios.

## Sync all wallets

**Refresh** in the header reads the local wallet. Select **Sync** beside
the unit selector at the bottom of the window to start a background
sync immediately. `hw` contacts the configured servers for
**all portfolios**, including inactive ones. If a server has dropped a
pending payment you sent, `hw` may send it again. Sync never starts
automatically. It needs a successful wallet read and at least one
portfolio with a configured server.

You can browse the last saved data while `hw` works. The bottom left of
the window shows the current step. A progress bar appears when `hw`
gives a total for that step. It can start over for another batch.

- Select **Details** to see the progress of each portfolio and any
  notices. Closing these details lets sync continue.
- If `hw` reaches its address scan limit, a question opens. Check the
  network, portfolio, account and chain. Read the warning. Select
  **Yes** to keep looking or
  **No** to decline. The question can come up again. Closing the question
  cancels it without an answer.
- **Stop** replaces **Sync** during the run. Select it to interrupt the
  sync. This cannot undo a payment sent again or changes that `hw` has
  already saved.

When sync ends, the bottom left shows the selected wallet and portfolio
again. After a full sync, **Synced just now** changes to the elapsed
time in minutes, hours or days. This describes the last run in this
window. Partial results, skipped networks and failures keep their own
messages. The result stays beside **Details** until you sync again or
close the app. Select **Details** to see successful portfolios, skipped
networks and failures. A portfolio can succeed before another one on
the same network fails. After `hw` exits, the app refreshes the page
you are viewing, even after a failure or interruption.

## Open a transaction from the overview

**Recent transactions** shows up to six payments and receipts across
the selected portfolio’s visible, synced networks. The overview checks the
six newest rows on each network and skips dead transactions. If all six
are dead, open the network ledger to see older activity. Each row gives the
network, date in UTC, status and signed amount. Select a row to open its
details in the full ledger. You can also focus a link with Tab and press
Enter. Alt+Left returns to the overview.

**Needs attention** appears when there are pending payments or recent
transactions without tags. Select its heading to collapse the panel and
give recent transactions the full width. Select it again to reopen it.
In a narrow window the heading sits below the recent transactions.
The app remembers your choice across portfolios and restarts.

Collapsing the panel hides both kinds of reminder. You can still open
a pending payment in its network ledger to check its status. An online
payment may already have reached the network. The links only open details.

The untagged count covers the recent rows shown for that network. Open
the link to see **all** untagged rows in that ledger, starting at the
first untagged transaction from the overview. Links clear earlier searches
and filters. If the record has disappeared, refresh the overview.

## Compare monthly activity with a statement

**Monthly activity** loads after the overview appears. Choose a network
and select **View figures** for the transaction count, incoming and
outgoing amounts, fees and closing balance for the last six calendar
months. The table starts with the newest month. The chart runs from
oldest to newest.

- An asterisk marks a partial month. The date below the chart is the
  last block date known to this portfolio on that network. A dash means
  history is unavailable. A quiet month has zero incoming and outgoing
  amounts and retains its closing balance.
- The chart and the balance line in **View figures** use confirmed
  transactions. The line holds each daily balance until the next change
  or the last sync.
  The chart lists the number and signed amount of any unconfirmed
  transactions separately. They can explain a difference from the total.
- Outgoing includes fees. For a transfer of 40,000 sat with a 1,000 sat
  fee, the paying portfolio shows 41,000 sat outgoing. The receiving
  portfolio shows 40,000 sat incoming.

Compare a month with the [account statement](../docs/the-wallet.md#hw-report)
for that portfolio. Both use local dates and whole blocks. Near midnight
a transaction can appear in a different month from its UTC date in the
ledger. See [hw activity](../docs/transactions.md#hw-activity) for the rules.
After a sync in the terminal, select **Refresh** to read the new figures.

## Find out why a balance is unavailable

Bitcoin icons are orange and Bitcoin Cash icons are green. A solid
circle marks mainnet. An outline marks testnet or regtest.

The overview shows **Total**, **Spendable** and **Unspendable** for each
network. A nonzero unconfirmed amount appears under the network name.
Select the arrow beside the name for the confirmation figures and the
reasons coins are unavailable. A change output can be spendable before it
confirms. A confirmed coin can still be locked. **Not synced** means the
wallet has no balance information for that network.

In the expanded details, **Last sync** shows when this portfolio last
synced successfully on that network. **Block time** comes from the block
it reached. Both times are in UTC. A recent sync can return an older
block. Hover over the shortened hash to see it in full or use the copy
button. You can read these details offline after restarting the app.

- Select **Coins** to see all unspent outputs on a synced network.
  Select a nonzero **Unspendable** amount or a reason in the expanded
  details to start with matching coins.
- Use **Availability** to change the filter. Ctrl+F searches addresses,
  tags, labels, paths, short or full coin IDs and pending payment hashes.
  The footer totals the matching coins. **Clear** restores the whole list.
- Open a coin to inspect its address, path, tags, confirmations and lock.
  **View pending payment** opens the payment that spends the coin or
  replaces the transaction that created it. A tag lock can apply to an
  address with several tags. **Address tags** opens that exact address.
  A padlock marks each tag known to lock coins. Use the coin status to
  check whether this coin is available even if tag settings are unavailable.

Use **Transactions**, **Coins** and **Addresses** to switch tabs. Each
switch reads the selected list afresh. Refresh and unit changes within
a tab keep the filters and selected row when it is still available.

## Receive a payment

Check the selected portfolio, open **Addresses** for the payment network
and choose **Receiving**. Review the existing addresses and their labels.
**Unused** means the wallet has seen no transactions at that address.
You may already have given it to another payer.

Select **New address** to request a fresh address. You can do this offline,
even before the first sync. Wait for any sync or refresh to finish.

- With one account type, or with **bip44** or **bip84** selected in the
  filter, **New address** creates an address of that type immediately.
- With **All types** selected, choose **bip44** or **bip84** beside the
  list and select **Create**. The app preselects the type configured in
  `hw`. **Cancel** returns to the filters without issuing an address.

The list selects the new address and opens **Details**. If necessary, the
app clears the search and usage filter to show it. Add a label to record
who the address is for. Copy the full address or let the payer scan its
QR code. Neither includes an amount.

If the app cannot confirm the result, check the receiving list before
requesting another address. The app never repeats the request automatically.

## Find an issued address

Select **Addresses** beside the network name on the overview or open
the **Addresses** tab. Browsing, refreshing and copying never issue an
address. You can do all three before the first sync.

- Switch between **Receiving** and **Change**. Each list shows the newest
  addresses first, across account types. The counts include every
  address in each list.
- When the network has both account types, use **All types** to show
  only **bip44** or **bip84** addresses. Ctrl+F searches addresses,
  labels, tags and paths such as `bip84/0/1`. **Clear** resets the
  filters and search while keeping you on the same list.
- On a synced network, filter by **Used** or **Unused**. An address
  remains used after its coins are spent. **Received** shows how much
  came in over time. **Balance** shows how much remains. The footer
  totals the matching rows. Before the first sync, usage and amounts
  are unknown.
- Select a row to see the full address, path, tags and QR code. In a
  narrow window, press Enter on the row or select **Details**. Copy and
  the QR code both use the complete address, including the Bitcoin Cash
  prefix. Neither includes a payment amount.

## Find activity for a contact or tag

Open **Contacts** or **Tags** under **Directories**. Both lists are
available even if you have no portfolio. Press Ctrl+F to search and
select a row to see its details. In a narrow window, press Enter on the
row or choose **Details**.

Coloured dots beside tag names use the colours set in `hw`. The same dots
appear in lists, details, tooltips, edit dialogs and report filters.
Tags without a colour appear as plain text. Transactions, addresses,
coins and contacts show the first tag and a count of the others. For
example, **rent +2** means three tags. Hover over the cell for the full list.

- In **Contacts**, search by name, address, network or tag. Filter by
  tag use or choose **Held by a wallet** to see contacts whose addresses
  also belong to a wallet. Contact tags appear just below the name
  in **Details**. If a wallet holds the address, you can also see the
  wallet, portfolio and path.
- In **Tags**, search by name or colour. A padlock beside a tag name means
  the tag locks coins on addresses. The same icon appears when you add a
  tag to an address. Hover over the tag to see **Locks coins**.
  You can filter for tags that lock coins or for unused tags.
  Counts of tagged addresses, contacts
  and transactions cover **all wallets and portfolios**.

Under **Matching activity**, choose a synced network of the selected
portfolio. A contact opens transactions involving its exact address on
its network, even if several contacts share a name. When you receive a
payment, this excludes contacts who only received another output of the
same transaction. A tag opens transactions where `hw` reports that tag
on the transaction, a contact or a wallet
address. This can include a payment to a tagged contact when the payment
itself has no tags.

The ledger shows the filter above the rows and the matching amounts below
them. These amounts cover only the selected network and portfolio. Use
**Clear** to return to the full ledger.

## Edit records

Select a row and open **Details**. For a transaction, choose **Summary**.
Look for tags below the name or status, above the address and QR code.
Editing works offline. Wait for any sync or refresh to finish first.
Save or cancel a label before editing tags on the same record, and finish
a tag edit before changing the label.

- Select the pencil beside the label. Press Enter or select the checkmark
  to save. Clear the text to remove a label. Press Escape to cancel the
  edit and keep the panel open. Changing rows discards an unsaved draft.
- Select **+ Add tag** to browse tags in the panel. Type part of a name
  to narrow the list. Choose a match to apply it, or type a new name and
  select **Create**. A tag already on the record stays out of the list.
- Select **×** beside a tag to remove it. Contact tags, transaction tags
  and ordinary address tags need only one click. A padlock marks an address tag that
  locks coins. If the tag locks coins or the app cannot check its setting,
  review the warning and select **Remove tag** to confirm.

You can label receiving addresses and tag both receiving and change
addresses. Adding a locking tag to an address requires an extra **Add**
after selecting it. This can affect which coins you can spend.

A label or tag on a posted or pending transaction applies everywhere
that transaction appears, across portfolios and networks. The pencil
in **Summary** edits only the transaction label. If the heading comes
from a contact or address, the field starts empty. Clearing a saved
transaction label brings back the automatic description.

Use **Summary** to edit the transaction’s own tags. Tags on its contacts and addresses
stay separate. Select **Contact** or **Address** beside those tags to
open their owner. Only addresses in this portfolio have a link. You can
also add a contact’s tag to the transaction itself.

In the shared directories, **New contact** and **Set up tag** have an
arrow beside the tag field. Choose an existing name or type one. Long
lists include a search field. Check the name and colour before saving.

- In **Contacts**, select **New contact** and choose the network. Enter
  the address and optionally a label and a tag. To change the label, select
  the pencil at the top of **Contact details**. Press Enter to save or
  save an empty field to clear the label. This changes only the contact
  on the selected network, even if a wallet holds the address. The same
  applies to **Add tag** and **×**. Tagging a contact never locks coins.
  **Delete contact** removes the address book
  entry and its tags. A wallet that holds the address keeps it.
- In **Tags**, select **Set up tag** to create a tag or set its colour.
  Choosing an existing tag loads its current colour. In **Details**,
  select a dot in the **Colour** row to change it immediately. The ring
  marks the current choice. Select the hollow circle to remove the colour.
  To rename a tag, select the pencil beside its name. Press Enter or select
  the checkmark to rename it everywhere. Tag names ignore case. **Delete
  tag** removes it from all records and removes its coin locks.

### Lock or unlock coins

In **Coins**, use the **Manual lock** switch below the status in
**Details**. Confirm with **Lock coin** or **Unlock coin**, or press
Escape to cancel. The switch controls only your lock on this coin.
A tag can still lock the coin when the switch is off. Coins held by
a pending payment or replacement, and coins protected because they
hold tokens, have no manual switch.

In **Tags**, use the **Locks coins** switch in **Details**. Review the
warning below it, then select **Lock coins** or **Unlock coins** to
confirm. Escape cancels the change. The switch shows the saved setting.

The lock applies to current and future coins at every address with that
tag across all wallets. Tags on contacts and transactions do not lock
coins. A new lock can prevent signing or sending a pending payment.
It cannot stop a payment already sent. Unlocking removes only that tag's
lock. After the refresh, read any payment warning and check **Spendable**.

After each request the app reloads the portfolio figures and the current
list. A filter can hide a changed row. Use **Clear** to see all rows.
If the app cannot confirm a change, check the refreshed records before
trying again. If the refresh failed, select **Refresh** first.

## Preview and save reports

Select **Reports** under **Accounting**. Check the scope and period
below the form before choosing **Preview**. The reports use the data
that `hw` has already synced. The unit selector only affects the screen.

| Choice | File and scope | Period |
| --- | --- | --- |
| Balances | [PDF](../docs/the-wallet.md#hw-report) of the selected portfolio’s confirmed holdings by network and address | End of a past day, or now |
| Transactions | [PDF](../docs/the-wallet.md#hw-report) of confirmed activity in the selected portfolio | From the first day through the last day, inclusive |
| Journal | [Ledger text](../docs/the-wallet.md#hw-exportjournal) for all wallets and portfolios, including unconfirmed transactions | All dates |
| Spreadsheet | [OpenDocument spreadsheet](../docs/the-wallet.md#hw-exportsheet) for all wallets and the address book | All dates |

Enter local dates as `YYYY-MM-DD`. Leave **As of** or **To** blank for now.
A closing date must be a day that has ended. Leave **From** blank to start
on the first day of the month containing the end date. **Holder** is an
optional name printed on the PDF.

Choose all records, untagged records or a single tag. In **Transactions**,
choose **All** for an account statement with running balances. A filtered
transaction statement shows received, sent and net amounts. It omits
balances because the selection can exclude payments.

A balance statement matches address tags. A transaction statement or
journal matches transaction tags unless you choose **Match tagged
addresses and contacts**. The spreadsheet applies the filter separately
to each tab and always lists every portfolio. Check the
[tag rules](../docs/tags.md) before sharing a file.

**Preview** asks `hw` to generate a private temporary file. Page through a
PDF or choose a spreadsheet tab. The preview shows up to ten data rows per
tab and up to 128 KiB of a journal. **Save As** copies the complete file
to a new local path. It never replaces an existing file. Cancel the chooser
to keep reviewing, or close the preview to discard the temporary copy.

If `hw` refuses a statement because it could miss transactions, the preview
shows why and **Save As** stays disabled. Close the preview, select
**Sync**, then preview the statement again.

PDF previews use `pdfinfo` and `pdftoppm` from Poppler (`poppler-utils` on
Ubuntu). Spreadsheet previews use `unzip`. If a viewer is missing, you
can still save the generated file.

## Work with the ledger

- **Refresh** (F5 or Ctrl+R) reads local data again. You can browse the
  wallet while `hw sync` runs in a terminal. The new data becomes visible
  when the sync commits its changes. Press **Refresh** after it finishes.
  A failed refresh leaves the last successful view visible with a warning.
- Choose a synced network to see its transactions. **Overview**, the
  transaction list and **Summary** use the same description. A transaction
  label takes priority. Without one, a payment to a single contact shows
  the contact name, and a receipt at one wallet address shows its label.
  If there is no clear name, you see the transaction type.
- Press Ctrl+F to search for the description you saw on **Overview**.
  Search also matches contact names, identifiers, directions and tags.
  Every search word must match somewhere in the transaction.
- Choose **Incoming**, **Outgoing** or **Pending** to narrow the list.
  **All** includes internal transfers. Pick a transaction or contact tag
  from **Any tag** to narrow the results further. **Untagged** finds
  transactions with no tag of their own and no tagged contact. Tags on
  your own addresses group coins and do not affect these filters.
- Hover over **Tags** to see which tags the column includes. Each row
  shows the first tag and a count of other distinct tags. Hover over
  the cell to see the transaction’s tags and each contact’s tags.
  A shared tag appears under each source and counts once in the row.
  **Summary** shows wallet address tags separately. **Inputs** and
  **Outputs** list them beside the corresponding addresses. All three
  tabs show a padlock beside each address tag known to lock coins.
  The same tag on a contact or transaction shows no padlock.
- **Clear** resets search and filters together. Refreshing or changing
  units keeps the filters. If a selected tag disappears during a refresh,
  the list stays empty until you change or clear that filter.
- Choose **Compact** beside search to fit more rows. Refreshing or
  changing units keeps this setting and brings the selected transaction
  back into view if it still matches. After a sync, the selection follows
  a sent payment from **Pending** into history.
- Select a row to inspect it. In a narrow window, choose **Details** or
  press Enter on the row.
- Use the bottom bar to change units for this session. The initial setting
  comes from `hw`. Whole coins use the currency of each network.

The figures above the list cover the whole network in this portfolio.
**Unspendable** is the difference between **Total** and **Spendable**.
Short windows hide this strip to leave more room for rows.

The figures below the list cover the matching rows. **Posted** includes
unconfirmed history. **Pending** shows proposed amounts separately,
including conflicted payments and those awaiting a network update. A dead
or replaced transaction stays available for inspection and contributes
nothing to either total. Internal transfers affect the totals only by
their net effect on this portfolio, usually the fee.

Running balances always describe the full history. A dash means the value
is unavailable or does not apply.

Setup, signing and spending remain in the terminal. The app requests
the full history when opening a network ledger and keeps it in memory. Reads
run in sequence. Each command sees its own database state. If pending
payments change while the app reads history, refresh again to get both
lists up to date.

## Navigate with the keyboard

Press Ctrl+F and type a tag or contact name. Press Enter to move to the
results. Use Up and Down to select a payment, then Enter to focus its
details. **Summary** shows the recipients and fee. Use Left or Right and
Space to select a different tab. Escape cancels an open edit. When no
edit is open, Escape closes details and returns to the selected row.

Ctrl+I toggles details. F9 toggles navigation. Alt+Left returns to the
overview.

## Inspect a transaction

Select **Summary**, **Outputs** or **Inputs** in the details pane. The pane
keeps the same width and tab as you move between rows. Copy buttons put
the full identifier, address or spent coin reference on the clipboard.

- **Summary** starts with the net change in this portfolio. A receipt
  names the receiving address by its label and path. **From** identifies
  another portfolio only when it supplied every input. A payment shows
  recipients, any change returned to this portfolio and the transaction
  fee. An internal transfer shows the
  source and the amounts moved within the portfolio. Follow the link
  below the first two destinations to see the rest in **Outputs**.
- **Outputs** starts with this portfolio’s receipts for incoming payments
  and with recipients for outgoing payments. Contacts and labelled
  addresses come first within a group, then larger amounts. Summary
  shows one total per address. Outputs lists each payment to that address
  in its original order, including repeated payments.
- **Inputs** lists this portfolio first, then other known portfolios,
  then the remaining inputs. Each entry gives the amount spent and, when
  available, individual coins with their transaction IDs and output indexes.
  Both address lists keep labels, paths, tags and nonstandard entries.

An output to this portfolio can be an intentional payment. The app uses
**Change** only when `hw` identifies it. With an unclassified output,
**To this portfolio** can include both payments and change. **Change added
to fee** in Technical details is already part of the fee.

An unsigned payment has an unsigned transaction hash. After signing, the
pending payment also has a transaction ID. Proposed and observed replacements
have different labels. Expand **Technical details** for the fee rate, size,
block position, account types and lock time. On a receipt, the fee for the
whole transaction appears here because it need not be an expense of this
portfolio.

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

The GTK tests need an isolated display at the default font scale. Copy
tests replace that display's clipboard. In a private Xvfb session, run
`cargo test --locked -p hw-gui -- --ignored`. These tests use the same
synthetic transactions, balances, addresses, coins, contacts and tags as
the client tests.

The [sync process tests](hw-client/tests/client/sync_events.rs) replay
events from `hw` through a synthetic child process. The
[window tests](wallet/src/application/sync_tests.rs) check background
progress, on-demand details, scan consent, interruption and refresh. The
[results tests](wallet/src/screens/sync/tests.rs) cover successful,
skipped and failed networks, including a failure after an earlier
portfolio on the same network succeeded.

The [monthly activity tests](hw-client/tests/client/monthly.rs) use six
synthetic responses from the wallet's JSON tests. The
[last sync tests](hw-client/tests/client/last_sync.rs) cover a funded
portfolio, a known zero balance and a network that has never synced.
