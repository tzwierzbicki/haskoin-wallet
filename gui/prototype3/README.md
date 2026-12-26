# Prototype 3 — Portfolio overview and ledger

Run `cargo run -p hw-gui-prototype3` from `gui/`. The app uses invented
wallets. It simulates signing and sending in memory, asks for no secrets,
writes no payment files and never runs `hw`. Closing the app discards edits.
For a PNG of each screen, set `HW_GUI_SCREENSHOTS` to an existing output
directory before starting the app. See [the GUI notes](../../claude-notes/gui.md)
for the private display command.

## Start with the portfolio

The navy toolbar keeps the active portfolio, Sync, Receive and New Payment
in the same place across pages. Open the portfolio name or press Ctrl+P
to compare balances, see the current accounts and switch portfolios.
The bottom bar changes the unit for all amounts.

Overview (Ctrl+1) uses the space beside the navigation for both networks.
Each small chart shows the balance since the portfolio opened, with its
own scale starting at zero. Open **Balance breakdown** to see how much is
locked and why. Choose BTC or BCH for the monthly chart and use **View
figures** for exact amounts, fees and closing balances.

**Needs attention** groups unsigned payments, unsent payments and missing
tags. **Recent transactions** lists the six most recent movements across
both networks. Open a row to select that transaction in its ledger. These
links clear previous filters so the requested transaction is visible.

## Work in the ledger

The lighter navigation pane leaves the strongest contrast for the figures.
The ledger keeps its running balance in a separate tinted column. Its
balance includes the entire network history. The footer totals only the
rows that match the search and filters, including pending payments. A
pending payment has no running balance until sent.

Use **Compact** to fit more rows. Ctrl+F focuses transaction search. The
inspector shows the selected transaction, its accounting fields and its
fee. Expand **Technical details** for identifiers, paths and entries.
Use Ctrl+I to toggle details and F9 to toggle navigation.

The window opens at 1360 × 870 and can shrink to 640 × 480. The inspector
stays at 340 scaled pixels across selections. At 1280 scaled pixels or
less it opens over the page. Enter or a double click opens it from a row.
At 940 or less the navigation folds as well. Short windows give the
balance strip's space to the ledger.

## Prepare a payment

Choose the source network, enter recipients, then select a fee rate. The
payment summary updates as you type. In a narrow window, **Payment Summary**
opens the estimate and actions. **Review Payment** lists the complete
addresses, each amount, the fee and the total debit. Return to the draft
or continue to the simulated signing confirmation.

## Shared code

For a direct comparison, this crate imports the data model, fixtures,
calculations, formatting, reports and unchanged screens from Prototype 2
by relative path. The window, overview, ledger, inspector and payment flow
live here. Changes to a shared module affect both prototypes. Run Cargo
checks from the workspace. See [design.md](../design.md) for the intended
interface with `hw`.
