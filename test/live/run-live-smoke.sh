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
  echo "=== 2. Real srt host-daemon sandbox smoke ==="
  IXTTY serve --sandbox srt | jq -e '.ok == true and .result.sandbox.mode == "srt"' >/dev/null
  IXTTY open --session srt_smoke --wait-ms 200 -- python3 -c 'import sys; print("SRT_TTY=" + str(sys.stdin.isatty()))' >/dev/null
  IXTTY wait --session srt_smoke --text "SRT_TTY=True" --exit --timeout-ms 5000 | jq -e '.ok == true and .result.matched == true and .result.exit_code == 0' >/dev/null
  IXTTY close --session srt_smoke >/dev/null
  IXTTY serve --stop >/dev/null
  echo "srt smoke: PASS"
else
  echo "srt not installed; skipping srt live smoke"
fi
