---
name: ixtty
description: Drive, inspect, and verify interactive terminal programs and TUIs inside real POSIX PTYs with the `ixtty` CLI (`libvterm` screen snapshots, structured keys, event-driven waits, styled highlight inspection, host-enforced `srt` sandboxing, and interactive user attach/handoff). Use when working with TUI apps (`ratatui`, `bubbletea`, `curses`, `fzf`, `emacs -nw`), REPLs, debuggers, or interactive CLIs that require a real TTY.
---

# ixtty

`ixtty` runs interactive terminal programs inside real POSIX PTYs, renders
terminal output through `libvterm` into clean structured snapshots, and returns
compact JSON envelopes (`ok`, `result`, `error`, `next`).

> **TUI debugging & verification:** when inspecting colors/styles, highlight
> rows, cell attributes, resize/reflow behavior, deterministic assertions, or
> raw escape sequences (`screen --format styled|cells`, `inspect`, `check`,
> `resize`, `signal`, `logs --raw`), read
> [references/tui-debugging.md](references/tui-debugging.md) first.

## Core PTY workflow

1. **Open an interactive command** (put target command and its flags after `--`;
   use `--replace` to restart an existing session with the same name):
   ```console
   ixtty open --session app [--rows 24] [--cols 80] [--cwd DIR] -- <cmd> [args...]
   ```
   Returns `running`, `exit_code`, `alt_screen`, `title`, `cursor`, `sandbox`,
   and the initial rendered `screen`.

2. **Send literal text (`send`) vs. named keys/chords (`key`)** (built-in settle
   wait + compact `changed_lines` delta):
   ```console
   ixtty send --session app --enter "help"
   ixtty send --session app --paste "multi-line text"
   ixtty key --session app Backspace
   ixtty key --session app Down Down Enter
   ixtty key --session app Ctrl+x Ctrl+s
   ixtty key --session app --repeat 3 Tab
   ```
   - `ixtty send` takes **positional** literal text (there is no `--text` flag)
     and types it verbatim — **never** pass key names (`Backspace`, `Enter`,
     `Ctrl+x`) to `send`.
   - `ixtty key` sends named keys and chords as separate arguments. Supported
     key names: `Enter`, `Tab`, `Shift+Tab` / `BackTab`, `Backspace`, `Escape`,
     `Space`, `Up`, `Down`, `Left`, `Right`, `Home`, `End`, `PageUp`,
     `PageDown`, `Insert`, `Delete`, `F1`..`F24`, single UTF-8 chars, and
     modifiers `Ctrl+`/`C-`, `Alt+`/`M-`, `Shift+`/`S-`.

3. **Wait on terminal state** (event-driven — never use shell `sleep` loops):
   ```console
   ixtty wait --session app --text "Ready" --timeout-ms 5000
   ixtty wait --session app --gone "Loading..." --idle-ms 200
   ixtty wait --session app --alt-screen true --timeout-ms 3000
   ixtty wait --session app --exit --timeout-ms 10000
   ```
   On timeout (`WAIT_TIMEOUT`), inspect `error.details.screen` to see what is
   actually rendered before deciding the next step.

4. **Read the current screen or diff**:
   ```console
   ixtty screen --session app
   ixtty screen --session app --diff
   ixtty screen --session app --scrollback 50
   ```

5. **Hand off to the user for passwords, 2FA, or manual interaction**:
   ```console
   ixtty handoff --session app --reason "Enter SSH passphrase"
   ```
   Ask the user to run the returned `ixtty attach --session app` command in
   their terminal (`attach` auto-detaches when the process exits, or the user
   can press `Ctrl+]` to detach early). After they finish, resume with
   `ixtty screen --session app`.

6. **Inspect status, list sessions, and clean up**:
   ```console
   ixtty status --session app
   ixtty sessions
   ixtty close --session app
   ```
   Always close sessions you opened when done so child process groups are
   terminated cleanly.

## Sandbox and host daemon (`ixtty serve`)

- Inside OS sandboxes like `srt`, allocating a PTY locally fails with
  `PTY_OPEN_FAILED`. Ask the user to start the host daemon outside the sandbox:
  ```console
  ixtty serve
  ```
- When `srt` is installed, `ixtty serve` automatically wraps every spawned PTY
  command in `srt` unless the host user explicitly opts out (`ixtty serve
  --no-sandbox`). Clients inside the sandbox cannot bypass this policy.
- **Per-session unsandboxed escape hatch (host-approved only):** `ixtty serve`
  exposes a host-only `admin/control.sock` (blocked inside `srt`). If a task
  genuinely requires running a TUI/command outside `srt`, request host-approved
  unsandboxed execution (for example `shell_command` with `no_sandbox=true` and
  a clear `reason` in `ellama`) to run:
  ```console
  ixtty open --unsandboxed --session app -- <cmd> [args...]
  ```
  This launches only that single session unsandboxed without restarting
  `ixtty serve` or interrupting any running sandboxed sessions. Subsequent
  `screen`/`send`/`key`/`wait`/`close` calls use the normal agent socket and do
  **not** need `no_sandbox=true`.
- Check host daemon state with `ixtty serve --status` and stop it with
  `ixtty serve --stop` (pass `--forbid-unsandboxed` to disable the admin socket).
