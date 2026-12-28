# ixtty Design

## Purpose

`ixtty` gives AI agents deterministic, low-token control over interactive
terminal and TUI programs (such as `ratatui`, `bubbletea`, `curses`, `fzf`,
REPLs, debuggers, and interactive CLIs) using real POSIX PTYs rendered through
a swappable virtual terminal engine.

## Core Design Principles

1. **Code owns terminal state and waiting.**
   Agents never parse raw ANSI escape codes or poll with `sleep` loops. `ixtty`
   renders PTY byte streams into a clean cell grid, tracks cursor, alternate
   screen, title, bell, and scrollback, answers terminal queries (DSR/DA) back
   to the PTY, and wakes event-driven `wait` calls as soon as output matches or
   settles.
2. **Swappable VT engine (`Vt_engine.S`).**
   `lib/vt/` defines an abstract `Vt_engine.S` module interface. The initial
   backend binds `libvterm` via small C stubs (`vterm_stubs.c`). Because
   `lib/daemon/` and `lib/core/` only talk to `Vt_engine.S` and pure
   `Ixtty_core.Screen` values, an alternative engine (such as `libghostty-vt` or
   a pure OCaml parser) can be added later without breaking the CLI, protocol,
   or skill.
3. **Host-enforced sandbox boundary (optional for user, non-bypassable by agent).**
   Inside OS sandboxes like `srt` (macOS Seatbelt / Linux bwrap), allocating a
   PTY (`/dev/ptmx`) or binding Unix sockets fails. `ixtty serve` runs on the
   host and listens on a Unix socket (`sessions/host.sock`). The **host user**
   chooses the sandbox policy when starting `ixtty serve`:
   - `--sandbox auto` (default): wraps every spawned PTY command with `srt` if
     `srt` is installed on `PATH`, otherwise runs directly.
   - `--sandbox srt`: fail-closed requirement for `srt`.
   - `--sandbox none` / `--no-sandbox`: explicit user opt-out on the host.
   - `--sandbox-cmd "<prefix>"`: custom wrapper prefix (e.g., `bwrap ... --`).
   - `--allow-cwd <dir>` (repeatable): restricts allowed working directories for
     spawned commands.
   - `--forbid-unsandboxed`: disables the host-only admin control socket so even
     host callers cannot open per-session unsandboxed PTYs.
   `ixtty serve` listens on two sockets:
   - `sessions/host.sock` (agent socket, allowed inside `srt`): unconditionally
     rejects `unsandboxed: true` (`SANDBOX_BYPASS_DENIED`).
   - `admin/control.sock` (host-only socket, mode `0700`/`0600`, excluded from
     `srt`'s `allowUnixSockets`): accepts `ixtty open --unsandboxed` to launch a
     single unsandboxed session (`sandbox.mode = "none"`) without restarting the
     daemon or interrupting any running sandboxed sessions. Once opened, the
     agent can inspect and drive that session normally over `sessions/host.sock`.
4. **Compact, bounded JSON envelopes.**
   Every non-interactive CLI command prints a single bounded JSON envelope:
   - Success: `{"ok": true, "result": {...}, "next"?: "..."}`
   - Failure: `{"ok": false, "error": {"domain": "...", "code": "...", "message": "...", "details"?: ...}, "next"?: "..."}`
   Failure domains: `contract`, `environment`, `target`, `timeout`, `protocol`.
5. **Clean process-group cleanup.**
   Each session spawns its child in a new session (`setsid`) and controlling
   TTY (`TIOCSCTTY`). Closing a session or stopping the daemon signals the
   entire process group (`kill(-pid, ...)`): `SIGINT` -> `SIGTERM` -> `SIGKILL`.

## Architecture

```
CLI (ixtty)  <-- Unix socket (ixtty.v1 JSON lines) -->  Daemon (ixtty serve / per-session)
                                                           |
                                                           +-- Sandbox_policy (host-owned)
                                                           +-- Pty (openpty / fork / TIOCSWINSZ)
                                                           +-- Vt_engine (libvterm C stubs)
                                                           +-- Raw log & scrollback ring buffers
```

### Socket Discovery

When a client command runs (e.g. `ixtty open`, `ixtty screen`):
1. If `IXTTY_SOCKET` is set, connect to that socket directly.
2. Otherwise, check `sessions/host.sock` under the state directory
   (`IXTTY_STATE_DIR`, `~/Library/Application Support/ixtty` on macOS, or
   `$XDG_STATE_HOME/ixtty` / `~/.local/state/ixtty` on Linux). If reachable,
   route the request to the multi-session host daemon.
3. Otherwise, fall back to a per-session local daemon at
   `sessions/<slug>/daemon.sock` (started automatically on `open`). If local PTY
   allocation fails with `EPERM`/`EACCES`/`ENOENT`, return an `environment`
   error instructing the agent to ask the user to start `ixtty serve` on the
   host.

### `libvterm` C Binding Safety

- Each `VTerm` instance lives inside an OCaml custom block with a C finalizer
  (`vterm_free`).
- All `libvterm` callbacks (`output`, `settermprop`, `bell`, `sb_pushline`,
  `sb_clear`) execute strictly in C with zero OCaml allocations or callbacks
  into the OCaml runtime.
- `vterm_output_set_callback` buffers terminal responses (such as DSR cursor
  position replies `\x1b[row;colR` and encoded keystrokes from
  `vterm_keyboard_key`) in a C growable buffer drained by OCaml right after
  `feed` or `encode_key`. The daemon writes drained reply bytes directly back to
  the PTY master fd so TUI frameworks that probe terminal capabilities never
  hang.

### Interactive User Attach (`handoff` / `attach`)

When a terminal session requires human input (password, 2FA, SSH passphrase, or
direct inspection), the agent calls `ixtty handoff --session <name> --reason "..."`
and asks the user to run `ixtty attach --session <name>`. `attach` opens a
streaming bridge over the daemon socket, puts the user's TTY into raw mode,
replays the current screen, streams live I/O bidirectionally, and detaches
cleanly on `Ctrl+]` without terminating the session.

## Verification Strategy

1. `ixtty_core` expect tests: key parsing, screen diffing, style span grouping,
   highlight detection, sandbox argv wrapping, `allow-cwd` path checks, ring
   buffers, and envelopes.
2. `ixtty_vt` expect tests: ANSI/256/truecolor cells, cursor movement,
   alt-screen switching, UTF-8/wide glyphs, resize + reflow, scrollback ring
   buffer, keyboard encoding (including DECCKM application cursor keys and
   bracketed paste), and DSR cursor query reply generation.
3. End-to-end cram tests (`test/cli.t`): real PTY lifecycle, interactive Python
   TUI input/wait/screen/inspect/check/resize/logs/close, host daemon `serve`
   with `--sandbox-cmd` and `--allow-cwd` verifying non-bypassability.
4. Live smoke test (`test/live/run-live-smoke.sh`): real `curses` TUI + `srt`
   sandbox smoke when `srt` is installed.
