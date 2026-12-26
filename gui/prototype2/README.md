# Prototype 2: the ledger

The second prototype of the desktop app of `hw`, of December 2026. It shows
the same screens as the first one, with invented data, and does not run
`hw`. It tries another look. The decisions that the prototypes share are in
`../design.md`.

Run it from `gui/`: `cargo run -p hw-gui-prototype2`. With
`HW_GUI_SCREENSHOTS=DIR`, it shows each screen in turn, writes each to a PNG
file in `DIR`, and quits (see `../../claude-notes/gui.md` to run it on a
display nobody sees).

## The ledger

The main task is to read a statement and act on a row without losing
one's place. The navigation, ledger and inspector share a window. The
table stays in chain order with the newest transactions first. Select a
row with a click or the arrow keys to see its details and actions.

- **Navigation.** The dark blue pane identifies the app and stays in the
  same place across pages. The portfolio button shows the active portfolio,
  wallet and description. Ctrl+P opens the switcher. Network symbols and
  names match those in Summary. Totals align at the right. Preferences
  and Keyboard Shortcuts sit below the list.
- **Header.** Sync, Receive and New Payment have icons and labels. The
  current task gets the strongest colour. New Payment leaves the header
  while editing a payment. A portfolio without networks cannot start a
  payment from the header.
- **Ledger.** An underline marks the current tab. A tint marks the active
  filter. A coloured edge and a tint mark the selected row. Column titles
  sit on a blue-grey band, aligned with the cells below. Thin horizontal
  lines separate rows about 38 pixels high. Descriptions can use the space
  left by fixed columns. Hover over shortened text to read all of it.
- **Inspector.** The title, amount and state come first. The details
  scroll while actions stay at the bottom. Ctrl+I or the side pane button
  closes the inspector. Use the named button in the header to reopen it.
- **Status bar.** The bottom of the window shows the last sync or its
  progress, the chain tips and the unit for all amounts. The whole coin is
  btc or bch according to the network.

The window opens at 1320 × 840 and can shrink to 640 × 480. The navigation
uses 238 to 248 pixels. The inspector stays at 320 scaled pixels so that
selecting a different row keeps the ledger columns in place. At 1280
scaled pixels or less, the inspector slides over the page. Enter or a
double click on a row opens it. At 940 or less, the navigation folds too.
F9 toggles it.
When space is tight, Sync and Receive keep their icons and tooltips, and
New Payment reads Pay. Review Payment and Preview & Save open the actions
for the two forms when the inspector is closed.

## Type and colour

Use the system font with tabular digits for amounts and counts. Keep
amounts right-aligned in the tables. The heading or network name gives the
unit, so each column can keep the decimal points aligned. Trailing zeros
stay visible at 65% opacity. The two sides of the statement have separate
columns for outgoing and incoming amounts. Addresses, transaction ids and
paths use a monospace font.

Teal marks the main action, focus, selection and key amounts. Amber and
text identify payments that need action. The network symbols and tag
squares always appear next to names. Destructive actions use the system
warning colour.

| Role | Light | Dark |
| --- | --- | --- |
| Table and form | `#ffffff` | `#18212c` |
| Navigation | `#172b3d` | `#101923` |
| Inspector and totals | `#f6f9fb` | `#1d2835` |
| Column titles and status bar | `#edf2f6` | `#233242` |
| Body text | `#192d40` | `#e6edf4` |
| Main button | `#076f69` | `#087c75` |
| Selected row | `#ddf2ef` | `#1c4246` |

## The screens

- **Summary** compares Total, Spendable, Unspendable and Coins for each
  network. The unit appears beside the network name.
  - **Balance breakdown** expands below the totals. Each network has a
    column. Each part of `hw balances -v` has a row, including the reasons
    coins are locked. It starts closed so pending work and the activity
    chart fit in the opening view.
  - **Needs attention** offers Sign…, Send and Show beside the relevant
    transactions. Show opens the untagged transactions on that network and
    clears any earlier search and tag filter.
  - **Monthly activity** compares incoming amounts in teal and outgoing
    amounts in blue-grey. Choose a network next to the legend. The scale
    uses steps of 1, 2 or 5 times a power of ten. The chart covers up to
    six months, starting no earlier than the creation of the portfolio.
    The table below adds counts, fees and closing balances. Outgoing
    amounts include fees.
  - The inspector groups wallet, fingerprint, dates and counts above the
    accounts for each network. Switch Portfolio… opens the same switcher
    as the portfolio button.
- **A network** shows its totals above three tabs.
  - **Transactions** shows the date and time, short id, status marker,
    description, tag, outgoing amount, incoming amount and running balance.
    A hollow ring marks an unconfirmed transaction. An amber dot marks a
    pending one. A pending transaction has no effect on the balance yet.
    Its Balance cell reads “Not signed” or “Not sent”.
    The description uses the label, contact, destination portfolio or
    shortened address. Below 830 pixels the table hides the short id.
    Below 740 it also hides the tag to leave room for the description.
    Ctrl+F switches to Transactions and focuses the search from any
    network tab. The filter bar offers All, Incoming, Outgoing, Pending,
    Untagged and a choice of tag.
    The inspector shows the direction, amount, confirmations, date, block,
    transaction id with a copy button, fee, rate, size, lock time, short id,
    types, editable label and tags. Entries show paths for own addresses
    and full addresses with contact names for others. Depending on the
    transaction, the inspector offers Sign…, Send, Export…, Bump Fee…
    and Delete….
  - **Coins** shows the outpoint, address, path, confirmations, tag, state
    and amount. Unconfirmed coins come first. The total stays at the bottom.
    Below 920 pixels the table hides Path and Tag. Below 690 it also hides
    Confirmations. The inspector explains a lock and identifies the pending
    transaction when applicable. It offers Lock or Unlock where possible.
  - **Addresses** shows the path, address, label, tags, amount received,
    transaction count and use. Below 920 pixels the table hides Tags.
    Below 710 it also hides Path. The inspector shows the address with
    its QR code and a copy button.
- **New Payment** (Ctrl+N) shows the network and spendable balance above
  the recipients. Enter an address or choose a suggested contact. The
  name appears below the address so the amount column stays aligned.
  Max fills the remaining spendable amount after the other recipients and
  the fee. Add Recipient focuses the new address. The last row stays in
  the form. Below it are the label, tag and fee rate. Choose low, median,
  high or a custom rate. Selecting a contact supplies its tag.
  The inspector shows the total above the recipient subtotal, estimated
  fee and balance after payment. Save Unsigned… and Sign and Send… stay
  visible at the bottom. The signing dialog has a scrollable transaction
  review above the warning and hidden input fields.
- **Receive** (Ctrl+R) groups the QR code, address, path and Copy Address
  button between the account choices and the optional label and tag. The
  dialog scrolls on short screens.
- **Contacts** lists Name, Address, Network, Tag, Payments and Last
  payment. Below 730 pixels the address moves out of the table. The
  inspector shows the full address, tags and recent payments. Pay… fills
  in the first recipient. Rename… and Delete… are also available. Counts
  and recent payments exclude pending transactions.
- **Tags** shows which tags lock coins and counts the addresses, contacts
  and transactions for each tag. The inspector has the lock switch,
  Rename… and Delete….
- **Reports** prepares balance and account statements in PDF, a journal
  and a spreadsheet. The options follow the selected report type.
  Statements use the active portfolio and include all its networks.
  The journal and spreadsheet cover the whole wallet. Copy Command
  copies the displayed `hw` command. An invalid date or reversed period
  disables Copy Command and Save until corrected. Changing units keeps
  the draft.
  - Account statements accept a period preset or explicit dates.
    The preview shows each network's opening and closing balances, incoming
    and outgoing amounts, fees and number of transactions. Outgoing amounts
    include fees.
  - Balance statements use the balance at the end of the selected day.
    With a tag, the preview shows the holdings of addresses with that tag,
    as counted by `hw report --balances --tag`.
- **Preferences** sets the unit and style. Each network has a switch for
  visibility and expands to show its server. The two settings share a row
  because `hw` shows a network when its `host-NET` key names a server,
  `local` or `offline`.
- **Sync** simulates progress in the status bar and shows the scan question
  in a dialog.
- The **portfolio switcher** groups portfolios by wallet and shows their
  totals.
- **Keyboard Shortcuts** (Ctrl+?) and **About** are in the main menu.
