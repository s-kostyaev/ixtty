#!/usr/bin/env bash
set -euo pipefail

TMP_DIR="$(mktemp -d)"
BIN="${IXTTY_BIN:-$PWD/_build/default/bin/main.exe}"
trap 'IXTTY_STATE_DIR="$TMP_DIR/state" "$BIN" serve --stop >/dev/null 2>&1 || true; rm -rf "$TMP_DIR"' EXIT
export IXTTY_STATE_DIR="$TMP_DIR/state"

IXTTY() {
  "$BIN" "$@"
}

echo "=== 1. Real curses alt-screen TUI smoke ==="
cat > "$TMP_DIR/curses_app.py" <<'EOF'
import curses

def main(stdscr):
    curses.curs_set(0)
    items = ["Alpha", "Beta", "Gamma"]
    idx = 0
    picked = ""
    while True:
        stdscr.clear()
        h, w = stdscr.getmaxyx()
        stdscr.addstr(0, 0, f"CURSES DEMO ({h}x{w})")
        for i, item in enumerate(items):
            attr = curses.A_REVERSE if i == idx else curses.A_NORMAL
            stdscr.addstr(2 + i, 2, f" {item} ", attr)
        if picked:
            stdscr.addstr(6, 0, f"PICKED:{picked}")
        stdscr.refresh()
        ch = stdscr.getch()
        if ch == curses.KEY_DOWN:
            idx = (idx + 1) % len(items)
        elif ch == curses.KEY_UP:
            idx = (idx - 1) % len(items)
        elif ch in (10, 13, curses.KEY_ENTER):
            picked = items[idx]
        elif ch == ord('q'):
            break

curses.wrapper(main)
EOF

IXTTY serve --no-sandbox >/dev/null
IXTTY open --session cur --rows 16 --cols 60 -- python3 "$TMP_DIR/curses_app.py" >/dev/null
IXTTY wait --session cur --alt-screen true --text "CURSES DEMO (16x60)" --timeout-ms 4000 >/dev/null
IXTTY key --session cur Down Enter >/dev/null
IXTTY wait --session cur --text "PICKED:Beta" --timeout-ms 4000 >/dev/null
IXTTY check --session cur --expect-text "PICKED:Beta" --expect-alt-screen true --expect-running true | jq -e '.ok == true and .result.passed == true' >/dev/null
IXTTY key --session cur q >/dev/null
IXTTY wait --session cur --exit --timeout-ms 4000 | jq -e '.ok == true and .result.exit_code == 0' >/dev/null
IXTTY close --session cur >/dev/null
IXTTY serve --stop >/dev/null
echo "curses smoke: PASS"

if command -v srt >/dev/null 2>&1; then
  echo "=== 2. Real srt host-daemon sandbox + unsandboxed isolation smoke ==="
  IXTTY serve --sandbox srt | jq -e '.ok == true and .result.sandbox.mode == "srt" and .result.allow_unsandboxed_admin == true' >/dev/null
  # Start a long-running sandboxed session
  IXTTY open --session srt_bg --wait-ms 200 -- python3 -c 'import time, sys; print("BG_READY", flush=True); time.sleep(30)' >/dev/null
  IXTTY wait --session srt_bg --text "BG_READY" --timeout-ms 5000 >/dev/null
  # Host opens an unsandboxed session without interrupting srt_bg
  IXTTY open --unsandboxed --session host_unbox --wait-ms 200 -- python3 -c 'import sys; print("HOST_UNBOX_TTY=" + str(sys.stdin.isatty()))' >/dev/null
  IXTTY wait --session host_unbox --text "HOST_UNBOX_TTY=True" --exit --timeout-ms 5000 | jq -e '.ok == true and .result.exit_code == 0' >/dev/null
  IXTTY status --session host_unbox | jq -e '.result.sandbox.mode == "none"' >/dev/null
  # Confirm sandboxed background session is STILL alive and running inside srt
  IXTTY status --session srt_bg | jq -e '.ok == true and .result.running == true and .result.sandbox.mode == "srt"' >/dev/null
  # Confirm an agent inside srt CANNOT open --unsandboxed (admin socket denied)
  if srt -c "IXTTY_STATE_DIR='$TMP_DIR/state' '$BIN' open --unsandboxed --session hack -- echo nope" 2>/dev/null | jq -e '.ok == true' >/dev/null 2>&1; then
    echo "ERROR: srt was unexpectedly allowed to open --unsandboxed!" >&2
    exit 1
  fi
  IXTTY close --all >/dev/null
  IXTTY serve --stop >/dev/null
  echo "srt + unsandboxed isolation smoke: PASS"
else
  echo "srt not installed; skipping srt live smoke"
fi
