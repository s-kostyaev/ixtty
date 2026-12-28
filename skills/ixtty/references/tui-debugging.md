# TUI Debugging and Verification

Use these commands when developing, styling, or verifying TUI applications
(`ratatui`, `bubbletea`, `curses`, `textual`, `fzf`, `emacs -nw`) with `ixtty`.

## 1. Inspect highlights, colors, and layout

- **Surface active selections and colored banners automatically:**
  ```console
  ixtty inspect --session app
  ```
  Returns `cursor_cell`, `alt_screen`, `mouse_mode`, `title`, detected visual
  `highlights` (reverse-video, background-colored, or bold colored spans), and
  `truncated_rows` (lines hitting the right edge of the terminal).

- **Find text coordinates and styling:**
  ```console
  ixtty inspect --session app --text "Error"
  ixtty inspect --session app --row 4
  ixtty inspect --session app --row 4 --col 12
  ixtty inspect --session app --rect 0,0,5,79
  ```

- **Read full styled runs or cell grids:**
  ```console
  ixtty screen --session app --format styled
  ixtty screen --session app --format cells --rect 0,0,3,39
  ```
  `styled` groups adjacent non-default cells into compact `{col, text, fg, bg, attrs}`
  spans without dumping every blank space cell.

## 2. Verify responsive resize (`SIGWINCH`)

```console
ixtty resize --session app --rows 24 --cols 60
ixtty check --session app --no-truncated-lines --expect-running true
ixtty resize --session app --rows 40 --cols 120
```
`resize` sends `TIOCSWINSZ` (delivering `SIGWINCH` to the child process group)
and resizes `libvterm` with reflow enabled.

## 3. Deterministic pass/fail checks

```console
ixtty check --session app \
  --expect-text "Connected" \
  --forbid-text "Traceback" \
  --forbid-text "panic:" \
  --expect-running true \
  --expect-alt-screen true \
  --no-truncated-lines
```
Use `check` after driving a user flow to confirm screen assertions cleanly in a
single call.

## 4. Signals and logs (clean scrollback vs raw escapes)

```console
ixtty signal --session app INT          # INT, TERM, KILL, HUP, STOP, CONT, WINCH
ixtty logs --session app --tail 40      # clean scrollback + screen lines
ixtty logs --session app --since-last   # incremental clean output
ixtty logs --session app --raw --since-last --max-bytes 8192
```
Use `--raw` only when debugging escape sequences, cursor queries, or broken
redraws; prefer `screen` and `logs` (plain) for normal reasoning.

## 5. Common TUI pitfalls

- **Application cursor keys (DECCKM) and bracketed paste:** always use
  `ixtty key Up` / `ixtty send --paste` instead of hand-encoding `\x1b[A`,
  because `libvterm` encodes keys according to the terminal modes active in the
  session.
- **Unresponsive app after `Ctrl+c`:** full-screen TUIs often run in raw mode
  where `Ctrl+c` is handled by the app rather than `SIGINT`. Try `ixtty key
  --session app q` or `Escape`, then `ixtty signal --session app TERM`, or
  `ixtty close --session app`.
- **Stuck on prompt/password:** call `ixtty handoff --session app --reason "..."`
  instead of guessing secrets.
