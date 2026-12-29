# The GUI

See `gui/README.md` for the desktop app and an isolated launch, and
`gui/design.md` for the split between `hw-client` and `hw-gui`. Only the
three prototypes use invented data and never run `hw`.

## Checks

- Before a commit in `gui/`, run `cargo fmt --check`, `cargo clippy --all-targets
  -- -D warnings` and `cargo test`. The Haskell tools skip the GUI.
- When restoring the ledger selection, downcast each filtered item.
  `FilterListModel` declares a generic item type. Iterating directly as
  `BoxedAnyObject` panics on a unit change or refresh with a selection.
- If Enter selects a payment but arrows stay in search, call `grab_focus`
  on the column view before `scroll_to` with `ListScrollFlags::FOCUS`.
  The flag alone left focus outside the table after closing details too.
- GTK tests need a private display and clipboard. See Development in `gui/README.md`.
- Scan the whole window when checking Receive. A scanner read both QR codes
  through the modal shade until we hid the inspector code in `wallet.css`.
- Walk an unpresented dialog from `dialog.child()`. For page buttons use
  the toolbar content as in `test_support::sync_dialog` to skip the Back action.
- Check scan questions at 640 × 480. A short progress view can hide
  both answers below the fold even when a widget test clicks them.
  Reserve space as in `screens/sync/run.rs`.
- A GTK critical in `gtk_widget_is_ancestor` can mean focus was lost. On a
  startup failure with no sidebar, focus Refresh as it becomes enabled.
  In a narrow inspector, focus the pencil or Add tag before removing its
  focused form on refresh. Check with `G_DEBUG=fatal-warnings` on a private display.
- A startup abort in `g_variant_new_signature` can come from an exported
  window action. Check its parameter type with `Variant::is_signature`.
  GVariant accepts `Option<String>` (`ms`), but D-Bus rejects it when
  `org.gtk.Actions.DescribeAll` runs. Direct button tests miss this.
- For the GUI memory peak on Linux, read `VmHWM` in the GUI process's
  `/proc/self/status` after opening and refreshing. External `time -v`
  can report the larger peak of the child `hw`. Measure that command alone.
- `private-display` replaces `HOME`. For a prepared synthetic wallet pass
  `env HOME="$scratch/home"` after the helper. Put the matching `hw` first
  on `PATH` and isolate `XDG_STATE_HOME` for the saved portfolio choice.
- Python launchers must pass `WAYLAND_SOCKET` and any mock store sockets
  in `pass_fds`. Keeping the environment alone loses the display.
- Clipped portfolio names in a popover with horizontal scrolling disabled:
  set `width_request` on the scrolled window. `min_content_width` had no effect.
- To check reads during sync without a server, hold `BEGIN IMMEDIATE` on
  a prepared synthetic WAL database and change a transaction label. Wait
  for the GUI to display the old label before committing. Refresh must
  show the new one. A second writer should still time out after 3 seconds.
- A stale count after switching between empty search results means the
  outer GTK filter emitted no change. Watch its source too, as in
  `ledger/table.rs` (`observe`). The underlying list can change size.
- For contact links, check inputs and outputs too. A wallet-held address
  can be absent from `contacts` (see `address-book.md`). On receipts skip
  `otheroutputs` as in `counterpartAddresses` in `Database/TxInfo.hs`.
  Keep explicit `contacts` for payments in preparation (`shownCounterparts`).
- A GTK tick runs before paint. For deferred reads, mark the overview at
  `after-paint` and check the marker when `hw activity` starts.
- To check tag lock warnings, prepare a payment first and lock a tag on
  its input address. A successful JSON reply can have a warning on stderr.
- For month boundaries use the portfolio's statement, including blocks
  of other portfolios. In the two-portfolio trial a higher block dated
  31 October put a 1 November receipt in October. See `activity.md`.
- When a tag disappears on refresh, an invalid selection in `AdwComboRow`
  can leave the first item selected. In Reports this silently selected
  every record. Keep the missing tag as a separate choice and block Preview.

## Seeing the screens

- `HW_GUI_SCREENSHOTS=DIR` makes a prototype show each screen, write it to a
  PNG in DIR and quit (`src/ui/screenshots.rs`). Run it on Xvfb, never on the
  desktop of the user, whose `WAYLAND_DISPLAY` is set: in `gui/`,
  `env -u WAYLAND_DISPLAY GDK_BACKEND=x11 xvfb-run -a -s "-screen 0 1400x900x24" cargo run -p CRATE`
  (`hw-gui-prototype1`, `hw-gui-prototype2`, `hw-gui-prototype3`).
- To shrink a window, call `set_default_size` after the first layout.
  On Xvfb a 640 × 480 window gave 630 × 470 in the PNG.
- On the Broadway backend, dialogs are missing from the captures: use Xvfb.
- Capture an open popover separately with `WidgetPaintable` for correct placement.
- For checkmarks in a closed dropdown read `visible` after mapping, as in `edit/tests.rs`.
- Search showing every tag in a custom dropdown needs an explicit expression
  for the string property, even with `from_strings`. See `ledger/tag.rs`.

## Layout

- Check amount alignment with unequal totals in satoshis. A `GtkSizeGroup`
  shares widths. The amount must also expand and align to the end.
- To check a wallet name in the footer, wait for layout and check both
  `label.is_mapped()` and `!label.layout().is_ellipsized()`. The label's
  text still includes the portfolio when only the wallet number fits.
- Only one `AdwBreakpoint` applies per window or `AdwBreakpointBin`.
  Repeat the wider breakpoint's setters in the narrower one.
- For "GtkBox exceeds AdwBreakpointBin", match `as_ptr()` and measure each
  child. At 300 px high the list needed 336 px. At 640 px wide and 120 dpi
  the toolbar needed 676 px until search could shrink to one character.
  Resize from wide to 640 px too. The toolbar can be clipped while Details folds.
- Put column breakpoints on the table's bin in `ledger/table.rs`. Folding or
  closing the inspector changes the table width at the same window width.
- Narrow details from a link need nonzero table width (`Register::inspect`).
  On refresh, pin them through first layout to avoid a flash (`Sheet::reopen`).
- An inspector wider than the split view maximum needs horizontal policy
  `Automatic` and wrapped fields. `Never` passes on the contents’ minimum width.
- A list inside the scrolling inspector may show just one row despite
  `propagate_natural_height`. Set `min_content_height` as in `edit/suggestions.rs`.
- An inline editor can have focus below the visible area. Wait a frame for
  layout before calling `Viewport::scroll_to` as in `edit/inline.rs` (`reveal`).
- If a wrapped identifier shows a hyphen absent from the clipboard, disable
  automatic Pango hyphens as in `wrapped` in the ledger inspector.
- A long contact name can squeeze a payment amount onto several lines
  inside a fixed-width inspector. Wrap only the name in that row. Check
  the amount's Pango line count as well as the width of the pane.
- A dialog can select its first label on opening. Set the scrolled
  window as the focus widget as in `overview/monthly/figures.rs`. If
  the selection persists during a refresh, call `grab_focus` on the
  scrolled window at map time as in `screens/sync.rs`.
- In Prototype 3, keep the short-window breakpoint in `network.rs` on
  its own bin around the table. The height rule can then hide the balance
  strip while the inner width rules still hide the extra columns.

## Style

- The dark colours are in `src/style-dark.css`, loaded while the style is
  dark: the `prefers-color-scheme` query of GTK's CSS did not follow the dark
  style of libadwaita.
