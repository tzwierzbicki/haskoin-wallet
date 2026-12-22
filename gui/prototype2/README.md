# Prototype 2: the ledger

The second prototype of the desktop app of `hw`, of December 2026. It shows
the same screens as the first one, with invented data, and does not run
`hw`. It tries another look. The decisions that the prototypes share are in
`../design.md`.

Run it from `gui/`: `cargo run -p hw-gui-prototype2`. With
`HW_GUI_SCREENSHOTS=DIR`, it shows each screen in turn, writes each to a PNG
file in `DIR`, and quits (see `../../claude-notes/gui.md` to run it on a
display nobody sees).

## The brief

The look of professional accounting software. Simple and pure, efficient,
easy to understand and to use. Fresh and modern: not the dense grey windows
of the 2000s.

The first prototype looked like a website: cards with large rounded corners,
large figures, round icons, pill buttons, one centred column, and a page for
each detail. It was friendly, but it did not look serious enough for a
wallet. This prototype keeps its words and its good ideas, and changes the
form.

## What changes, and why

| Prototype 1                     | Prototype 2                                   | Why                                                           |
|---------------------------------|-----------------------------------------------|---------------------------------------------------------------|
| Cards, one per row              | Tables with columns and thin lines            | A ledger reads down a column; figures line up                 |
| A page for each detail          | An inspector at the right of the table        | The table stays in view; the eye does not lose its place      |
| A balance in 36-pixel figures   | A strip of figures, each with its caption     | Several figures compare at a glance                           |
| Send in three steps             | One form, with its totals beside it           | Every choice stays visible and can change in any order        |
| Colour as decoration            | Colour only for a meaning                     | A colour that means something is seen when it appears         |
| Large radius, shadows, pills    | Small radius, hairlines, no shadows           | Calm surfaces; the content draws the eye                      |
| A click on an amount cycles     | The unit in the status bar                    | The unit is a setting of the whole window, visible at all times |

## What it keeps from prototype 1

- The words of `hw`: portfolio, wallet, network, tag, contact, pending
  transaction, short id, outgoing, incoming, internal.
- The trailing zeros of an amount, dimmed, so the significant digits stand
  out.
- What needs the user, each with the button that does it.
- Contacts offered as one types a recipient.
- The transaction shown as `hw` shows it before signing, and the mnemonic
  typed hidden in a dialog, never kept.
- The fake sync, which ends on the scan question of `hw`.
- The light and dark styles of the system.

## The look

1. **Tables.** Every list is a table: a row of column titles, then one row
   for each item, with a thin line between rows and no line between
   columns. Figures are aligned on the right, text on the left. Rows are
   compact, about 34 pixels high, with 12 pixels at each side of a cell;
   the first and the last cell are 24 pixels from the edge, as the text of
   the page. A table reaches the edges of its pane. Columns do not sort:
   the order is the order of `hw` (chain order, the newest at the top).
   When the pane is narrow, the columns that the inspector repeats leave
   first (see the screens).
2. **Three panes.** At the left, the navigation. In the middle, the table
   or the form. At the right, the inspector: the details of the selected
   row, and the actions on it. Selecting a row never leaves the table. The
   inspector can be closed, and on a narrow window it slides over the table.
3. **Figures.** All figures use digits of one width (`.numeric`). An amount
   in a table has no unit: the column title or the strip above says it.
   Its trailing zeros are dimmed. Outgoing and incoming amounts are in two
   columns, with no sign and no colour, as on a bank statement. The running
   balance is the last column.
4. **Type.** The font of the system, in three sizes only: the body; a
   caption (about 0.85 em) for column titles and field names; a larger size
   (about 1.4 em, weight 600) for the figures of a strip and the title of
   the inspector. No weight above 700. Addresses, txids, short ids and paths
   are in the monospace font of the system, and only they are. Buttons and
   the titles of header bars and dialogs follow the header capitalization
   of the GNOME guidelines ("New Payment…", "Pending Transaction", "Sign
   and Send"); section headings, column titles and field names are in
   sentence case ("Locked by you", "Last payment").
5. **Colour.** Neutral greys, with black text. One accent, a deep teal from
   the logo of `hw`, for the selection, the focus and the one main button
   of a screen. The selected row of a table has a light tint of the
   accent, under text that keeps its colour, so the row stays calm.
   Amber marks what waits for the user (not signed, not sent).
   Red is for what destroys (delete). Nothing else has a colour, except the
   tags, as a small square before their name.
6. **Lines and shapes.** Panes and sections are separated by hairlines, not
   by shadows or cards. Buttons and fields have a radius of 6 pixels,
   dialogs and popovers 10. Only popovers and dialogs have a shadow.
7. **Keyboard.** Each action has a shortcut, shown in its tooltip and in the
   shortcuts dialog (Ctrl+?). The arrows move in a table, and the inspector
   follows.
8. **Modern, not old.** No bevels, no gradients, no grid on every cell, no
   bar of icons without words, no menu bar, no tiny type. Generous margins
   around the tables, the header bars of libadwaita, the light and dark
   styles, and a layout that adapts to the width of the window.

### Colours

| Role                    | Light                        | Dark                          |
|-------------------------|------------------------------|-------------------------------|
| Table, form             | `#ffffff`                    | `#1f1f21`                     |
| Navigation              | `#f5f5f6`                    | `#18181a`                     |
| Inspector               | `#fafafb`                    | `#242427`                     |
| Hairline                | currentColor at 9 %          | currentColor at 9 %           |
| Dimmed text             | currentColor at 58 %         | currentColor at 58 %          |
| Accent (background)     | `#0f6b74`                    | `#1b8b95`                     |
| Accent (text)           | `#0b5f67`                    | `#6fd0d8`                     |
| Selected row            | accent at 12 %               | accent at 24 %                |
| Waits for the user      | `#a65f00` (text), `#e8a317`  | `#f0b543`                     |

## The window

```
┌───────────────────────┬──────────────────────────────────────────────────────┬─────────────────────────┐
│ ▦ portfolio0 wallet0 ▾│ Bitcoin              Sync  Receive…  [New Payment…] ≡│ Transaction        ◫ ×  │
│   daily spending      ├──────────────────────────────────────────────────────┼─────────────────────────┤
│                       │ Total         Spendable     Unspendable   Coins      │ rent of December        │
│ Summary               │ 0.03964785    0.00863531    0.03101254    8          │ 0.00602115 btc Outgoing │
│                       │                                                      │ 3038 confirmations      │
│ Networks              │ [Transactions|Coins|Addresses]      [Search      ]   ├─────────────────────────┤
│ Bitcoin    0.03964785 │ All Incoming Outgoing Pending Untagged  [Any tag ▾]  │ Details                 │
│ Bitcoin C… 0.03658644 ├──────────────────────────────────────────────────────┤ Date          Block     │
│                       │ Date           Description         Tag    Out   Bal. │ Txid          ⧉         │
│ Records               │ 22 Dec 10:20 ● rent of January  rent 0.006 Not signed│ Fee           Fee rate  │
│ Contacts              │ 22 Dec 09:58 ○ Corner grocer   groc… 0.000      0.039 │ Label, Tags             │
│ Tags                  │ 1 Dec 08:30    rent of December    rent  0.006 0.044 │ Entries                 │
│ Reports               │ …                                                    │ [Export…] [Bump Fee…]   │
├───────────────────────┴──────────────────────────────────────────────────────┴─────────────────────────┤
│ ● Synced 2 minutes ago · btc block 975310 · bch block 931002                     Unit [btc|bit|sat]    │
└────────────────────────────────────────────────────────────────────────────────────────────────────────┘
```

- **Navigation** (220 to 230 pixels, an `AdwSidebar`). At the top, a
  button that opens the portfolio switcher: the portfolio and its wallet on
  the first line, its description on the second. Then Summary; the networks
  of the portfolio, each with its total at the right; then Contacts, Tags
  and Reports, under small dimmed section titles.
- **Content.** A header bar with the title at the left, and the actions at
  the right: Sync and Receive…, flat as GNOME header bars have them, New
  Payment…, the one button with a fill, and the main menu. New Payment…
  leaves the bar while its page is shown. Below the bar, the page.
- **Inspector** (300 to 320 pixels). Its own header bar with the title of
  what it shows and a button that closes it: the icon of a side pane, not a
  cross, because the cross of the window stands next to it. Ctrl+I opens and
  closes it. Its actions are in a bar at its bottom.
- **Widths.** The window opens at 1320 × 840 pixels and is at least 640
  wide. The side panes are narrow so that the ledger has about 755 pixels
  at the default width: room for its description and its tags. Below
  1280 pixels the inspector folds and slides over the page when a row is
  activated; below 940 the navigation folds too. A window applies one
  breakpoint at a time, so the narrower one folds both.
- **Status bar** (about 28 pixels, across the whole window). At the left,
  the sync: its state, or its progress while it runs. At the right, the unit
  of the amounts as a small toggle group (btc, bit, sat).

## The screens

- **Summary** of the portfolio.
  - A strip of the networks: one row for each network, its name, then
    Total, Spendable, Unspendable and Coins, the captions once above, so
    that the figures of the networks line up.
  - **Balances**: the parts of `hw balances -v` as rows (Spendable, Locked
    by tx, Locked by you, Locked by tag, Not spendable yet, then Total), and
    a column for each network, whose title names its unit ("Bitcoin, btc").
    The parts are rows so that the table keeps one column of figures for
    each network: with the parts as columns, two networks would need seven
    columns of figures, more than the pane holds. The words and the part
    "Locked by tag" are those of `hw`; the count of coins is in the strip.
  - **Needs attention**: a table of what waits for the user (a transaction
    to sign, one to send, transactions without a tag), with its network,
    status and amount, and the button that does it in the last column
    (Sign…, Send, Show).
  - **Monthly activity** of a network (a toggle group chooses it): a small
    bar chart of the months, incoming in the accent colour and outgoing in
    grey, the two bars of a month on half of its width. Two or three faint
    lines of a scale stand behind the bars, each with its value at the left
    (dimmed, in the unit of the window): steps of 1, 2 or 5 times a power
    of ten, the last at or above the tallest bar. Then the same months as
    a table: Month, Transactions, Incoming, Outgoing (fees included), Fees,
    Closing balance. The months are the last six, or fewer: none before
    the portfolio was created.
  - The inspector shows the portfolio: its name, wallet, fingerprint, date
    of creation, networks, accounts, and the time of the last sync.
- **A network** (Bitcoin, Bitcoin Cash): the strip of its figures, then
  three views, chosen by an inline view switcher.
  - **Transactions**: the ledger. Columns: Date (day and time, the time
    dimmed), Id (short id), a marker without a title, Description, Tag,
    Outgoing, Incoming, Balance. The marker is an amber dot for a pending
    transaction (not signed, or signed and not sent), a hollow ring for an
    unconfirmed one, and nothing for a confirmed one; its tooltip says the
    status in words. The description is the label, else the contact, else
    "Transfer to portfolio1" for a payment to another portfolio, else the
    address cut, dimmed. The count of confirmations is in the inspector
    only. Every column but Description has a fixed width
    that just fits its content and title; Description takes the rest, and
    a description still cut has a tooltip with the whole text. A tag is
    the category of a payment, so the ledger shows it at the default
    width: Id leaves when the page is narrower than 830 pixels, and Tag
    below 740, where Description would get less than about 160 pixels.
    The search (Ctrl+F) is at the right of the view switcher; a filter bar
    under them: All, Incoming, Outgoing, Pending, Untagged, and a tag. Its
    toggles are lighter than the view switcher, so the two rows do not
    look alike. A pending transaction has no balance: it does
    not count yet. Its Balance cell says why, in amber and in the caption
    size: "Not signed" or "Not sent". The words stand there, and not after
    the description, so that the description keeps its width. The inspector shows the transaction: its title, amount,
    direction and status (with the confirmations); its details (date and
    block, txid with a copy button, fee, fee rate, size, lock time, short
    id, types, label to edit, tags); its entries, from and to, as `hw`
    shows them (own addresses by their path, others by
    their full address and contact); and the actions that fit it: Sign…,
    Send, Export…, Bump Fee…, Delete…
  - **Coins**: Coin (its short id, as `hw` names a coin: `e9be205d:1`),
    Address, Path, Confirmations, Tag, State, Amount, with a row of totals
    at the bottom. State takes the words of `hw`: Spendable, Locked by tx
    (amber dot), Locked by you, Locked by tag, Not spendable yet (hollow
    dot). "Lock" alone could not say why a coin is not spendable. Path and
    Tag leave below 920 pixels. The unconfirmed coins come first. The
    inspector shows the coin, its state, the transaction that locks it
    (its description, then its short id), its address, and a button to
    lock or unlock it.
  - **Addresses**: Path, Address, Label (change addresses say so, dimmed),
    Tags, Received, Transactions, Use (Used or Unused). Tags leaves below
    920 pixels. The inspector shows the address with its QR code and a copy
    button.
- **New Payment** (Ctrl+N), a page of the content. At the top, the network
  to pay from, with what is spendable on it. Then the recipients as a table
  you fill in: Pay to (an address or a contact, with suggestions), the
  contact of the address, Amount (its title names the unit), a Max button,
  and a button to remove the row; "Add Recipient" below. Amount is just
  wide enough for an amount of 8 decimals, and Pay to takes the rest, so
  that a bc1q address (42 characters) shows whole at the default width. Then the label,
  the tag (a contact picked gives its tag), and the fee rate as a toggle
  group of the three rates of `fees` (low, median, high) and a custom rate.
  The inspector shows the totals, as at the bottom of an invoice:
  Recipients, Fee (rate × size), Total, Balance after; then "Save
  Unsigned…" and "Sign and Send…". "Sign and Send…" opens a dialog with
  the transaction as `hw` shows it, which scrolls, and under it, always in
  view, a warning that it cannot be undone and the mnemonic, hidden.
- **Receive** (Ctrl+R): a dialog with the network and the account, a new
  address with its QR code, a copy button, a label and a tag. It closes
  with the button of its header: a Done button beside it said the same.
- **Contacts**: Name, Address, Network, Tag, Payments, Last payment. The
  inspector shows the address, the tags and the recent payments, with
  Pay… (New Payment with the contact as first recipient), Rename… and
  Delete…. Payments, Last payment and the recent payments count only the
  transactions the network has, unconfirmed or confirmed: a pending
  transaction is not a payment yet.
- **Tags**: Tag, Locks coins, Addresses, Contacts, Transactions. The
  inspector has a switch for the lock, with Rename… and Delete….
- **Reports**: the files `hw` writes for an accountant: a balance statement
  and an account statement (`report`, in PDF), a journal (`exportjournal`)
  and a spreadsheet (`exportsheet`). A toggle group chooses the kind; a form
  below gives what fits it: the period of an account statement (with a menu
  of periods: this month, last month, this quarter, this year, last year),
  the day of a balance statement, a tag, and the holder of a PDF. Under the
  form, the command of `hw` that writes the file, with a copy button. The
  form has no choice of networks: `hw report` has none, and a report holds
  the networks of the portfolio. A PDF is for the active portfolio
  (`--wallet`, `--portfolio`); the journal and the spreadsheet hold the
  whole wallet. The inspector shows what the file will hold, for each
  network: the opening balance, incoming, outgoing (fees included) and
  closing balance of the period, the fees and the count of transactions;
  for a balance statement, the balance at the end of its day, or with a
  tag, what the addresses that have the tag held, as `hw report --balances
  --tag` counts it; then "Save…".
- **Preferences**: the unit and the style; then the networks, one row each:
  its switch shows or hides it, and it opens on its server. `hw` shows a
  network when its key `host-NET` names a server, `local` or `offline`, so
  the two settings are one row.
- **Sync**: the progress in the status bar, and the scan question of `hw` in
  an alert dialog.
- The **portfolio switcher**: a popover with a table of the portfolios, by
  wallet, with their totals.
- **Shortcuts** (Ctrl+?) and **About**.

The status bar names the coin of the page in its unit toggle: btc on the
pages of Bitcoin, bch on those of Bitcoin Cash.
