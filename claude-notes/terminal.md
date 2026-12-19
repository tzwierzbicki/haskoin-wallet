# The terminal of a secret

What `hw` does to the terminal while it asks for a secret: the echo, the
marks of a pasted text, the signals that end or stop `hw`, and the pager's
signals. The memory `security-triage-0.10-rulings` (groups 4 and 23) has the
decisions of the maintainer.

## Where it is

- `Cli/HiddenInput.hs` keeps the one state: hidden or not, the modes before,
  the marks, an open paste. `terminal` of `Cli/Prompt.hs` calls it for each
  question; `Main.hs` installs the signals (`endingOnSignals`, `handlingStops`).
- The requests `ESC [ ? 2004 h` and `l` go to the terminal of stdin
  (`toTerminal`), never to stderr: the errors may be a file or a pipe.
- A line read from a terminal holds 4095 bytes at most (`man termios`,
  canonical mode): `cutByTerminal`, refused by `askHidden` of `terminal`.

## Signals in the threaded runtime of GHC

- Checked with `strace -f -e trace=ioctl,kill,rt_sigaction` and `SigCgt` of
  `/proc/PID/status`. On SIGTSTP the runtime runs a C handler: it reads the
  modes of the terminal, sends itself SIGSTOP, and sets the modes again once
  continued, but only when the program changed them through a handle
  (`get_saved_termios`). It has no handler for SIGCONT.
- A program that sets the modes from the background is stopped (SIGTTOU): a
  handler that sets them after every stop makes `bg` stop `hw sync` again each
  time. `stoppedWithInputShown` only stops when `modesChanged` says no.
- `installHandler sigTSTP Default` gives the action of the system, not that
  handler: a handler of `hw` must note and put back the modes itself
  (`stoppedWithInputShown`), or a menu reads lines after `fg`.
- A Haskell handler runs on a thread of its own. `hSetEcho stdin` blocks
  there while the main thread reads stdin, which holds the handle: set the
  modes on the descriptor (`setTerminalAttributes stdInput`).
- The handler of GHC for SIGINT and a `CatchOnce` are reset at their first
  signal. A second signal less than 1 ms later, before `holdingSignals` is
  installed, ends `hw` by the action of the system, with no cleanup.
- While a pager runs, `whilePaging` (`Cli/Pager.hs`) ignores SIGINT from
  before the shell starts, so that dash, which stays the parent of less,
  does not die of a Ctrl-C that less handled.

## Tests

- The terminal of the tests is no controlling terminal: no key sends a
  signal. Send it (`hwSignalledAt`, `hwSignalledTwiceInPaste`, `hwStoppedAt`
  of `HwTestUtils.hs`). `hwWaitingAt` starts `hw` in a process group of its
  own: the system discards a default SIGTSTP in a group that no shell watches.
- Job control as a user has it: `hwStoppedThenInBackground` runs `bash -i` in a
  new session that opens the terminal again, its controlling terminal then, so
  `\x1a` and `bg` work. `withServerHolding` keeps `hw` waiting with no question.
- `runErr` of a run at a keyboard holds the requests for the marks.
  `MarkedPaste`, `InPieces` and `hwThenShell` play a paste and the shell
  after `hw`; `hwThenShellErrorsIn` puts stderr in a file.
- A variable in the `extra` of `hwAtKeyboard` replaces the `TERM` and `HOME`
  that the helper sets. The other helpers of a terminal add theirs first, and
  a program reads the first of two variables with one name.

## By hand

- A Python script with `pty.openpty`, `setsid` and `TIOCSCTTY` gives `hw` a
  controlling terminal, so `\x03` and `\x1a` are Ctrl-C and Ctrl-Z. `hw`
  started so is alone in its group: Ctrl-Z stops nothing. Start it from
  `bash --norc -i` or `dash -i` on that terminal to test a stop and `fg`.
- bash sets its own modes and marks at its prompt, so the modes read while
  `hw` is stopped are those of bash. dash sets none: read them there.
- `/bin/sh` is dash here, and `unshare` cannot bind bash over it. To check
  with bash, run `bash -c 'less'` with SIGINT ignored from the script.
