# The GUI

The desktop app in `gui/`: Rust, GTK4, libadwaita. Its design and its
decisions are in `gui/design.md`. The prototype shows invented data
(`gui/src/mock.rs`) and does not run `hw`.

## Checks

- In `gui/`, before a commit: `cargo fmt --check`, `cargo clippy --all-targets
  -- -D warnings` and `cargo test`. `haskell-format` and `haskell-dev` do not
  see `gui/`.

## Seeing the screens

- `HW_GUI_SCREENSHOTS=DIR` makes the app show each screen, write it to a PNG
  in DIR and quit (`gui/src/ui/screenshots.rs`). Run it on Xvfb, never on the
  desktop of the user, whose `WAYLAND_DISPLAY` is set:
  `env -u WAYLAND_DISPLAY GDK_BACKEND=x11 xvfb-run -a -s "-screen 0 1400x900x24" cargo run`.
- On the Broadway backend, dialogs are missing from the captures: use Xvfb.
- A popover captures as a square panel at the left edge of the window. The
  app shows it normally: the capture is wrong, not the layout.

## Style

- The dark colours are in `gui/src/style-dark.css`, loaded while the style is
  dark: the `prefers-color-scheme` query of GTK's CSS did not follow the dark
  style of libadwaita.
