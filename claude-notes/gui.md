# The GUI

The desktop app in `gui/`: Rust, GTK4, libadwaita. `gui/` is a Cargo
workspace with one crate for each prototype (`prototype1/`, …). The decisions
they share are in `gui/design.md`; each one's look is in its `README.md`. The
prototypes show invented data (`src/mock.rs`) and do not run `hw`.

## Checks

- In `gui/`, before a commit: `cargo fmt --check`, `cargo clippy --all-targets
  -- -D warnings` and `cargo test`. They cover every crate of the workspace.
  `haskell-format` and `haskell-dev` do not see `gui/`.

## Seeing the screens

- `HW_GUI_SCREENSHOTS=DIR` makes a prototype show each screen, write it to a
  PNG in DIR and quit (`src/ui/screenshots.rs`). Run it on Xvfb, never on the
  desktop of the user, whose `WAYLAND_DISPLAY` is set: in `gui/`,
  `env -u WAYLAND_DISPLAY GDK_BACKEND=x11 xvfb-run -a -s "-screen 0 1400x900x24" cargo run -p CRATE`
  (`hw-gui-prototype1`, `hw-gui-prototype2`, `hw-gui-prototype3`).
- To capture a smaller window, wait for the first layout before calling
  `set_default_size`. An immediate resize at the start of the tour kept
  the opening size. On Xvfb a 640 × 480 window gave 630 × 470 in the PNG.
- On the Broadway backend, dialogs are missing from the captures: use Xvfb.
- A popover captures as a square panel at the left edge of the window. The
  app shows it normally: the capture is wrong, not the layout.

## Layout

- An `AdwBreakpoint` of a window or `AdwBreakpointBin` applies one at a time:
  the narrower one must repeat every setter of the wider one, or the wider
  one's changes come back below it.
- "GtkBox exceeds AdwBreakpointBin width" on stderr: a page is wider than
  its pane at some width. Fold or drop columns at a breakpoint.
- If the inspector changes width with the selected row, check the horizontal
  policy of its scrolled window. `Never` passes the minimum width of the
  contents to the split view, even above its maximum. Use `Automatic` and
  wrap the fields inside the inspector.
- In Prototype 3, keep the short-window breakpoint in `network.rs` on
  its own bin around the table. The height rule can then hide the balance
  strip while the inner width rules still hide the extra columns.

## Style

- The dark colours are in `src/style-dark.css`, loaded while the style is
  dark: the `prefers-color-scheme` query of GTK's CSS did not follow the dark
  style of libadwaita.
