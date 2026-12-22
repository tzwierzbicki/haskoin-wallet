# Prototype 1: cards and a friendly look

The first prototype of the desktop app of `hw`, of December 2026. It shows
the screens with invented data and does not run `hw`. It is kept for its
ideas: the second prototype, in `../prototype2`, tries a more serious look.
The decisions that the prototypes share are in `../design.md`.

Run it from `gui/`: `cargo run -p hw-gui-prototype1`.

## The look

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

## The screens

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
