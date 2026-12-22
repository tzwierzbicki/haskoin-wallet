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
  `env -u WAYLAND_DISPLAY GDK_BACKEND=x11 xvfb-run -a -s "-screen 0 1400x900x24" cargo run -p hw-gui-prototype1`.
- On the Broadway backend, dialogs are missing from the captures: use Xvfb.
- A popover captures as a square panel at the left edge of the window. The
  app shows it normally: the capture is wrong, not the layout.

## Style

- The dark colours are in `src/style-dark.css`, loaded while the style is
  dark: the `prefers-color-scheme` query of GTK's CSS did not follow the dark
  style of libadwaita.
