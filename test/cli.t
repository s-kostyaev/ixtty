End-to-end CLI tests with real PTY sessions and host sandbox daemon.

  $ export IXTTY_STATE_DIR="$PWD/state"
  $ ixtty --version | jq -r '[.ok, .result.name, .result.vt_backend] | @tsv'
  true	ixtty	libvterm

Create a small interactive TUI script in Python (colored output, prompt, resize, exit):

  $ cat > mini_tui.py <<'EOF'
  > import signal, sys, os
  > def on_winch(signum, frame):
  >     sz = os.get_terminal_size()
  >     sys.stdout.write(f"\r\nRESIZED:{sz.lines}x{sz.columns}\r\n")
  >     sys.stdout.flush()
  > signal.signal(signal.SIGWINCH, on_winch)
  > sys.stdout.write("\x1b]0;MiniTUI\x07\x1b[7mMENU: Ready\x1b[0m\r\n")
  > sys.stdout.flush()
  > for line in sys.stdin:
  >     cmd = line.strip()
  >     if cmd == "quit":
  >         sys.stdout.write("BYE\r\n")
  >         sys.stdout.flush()
  >         break
  >     sys.stdout.write(f"\x1b[1;32mECHO:{cmd}\x1b[0m\r\n")
  >     sys.stdout.flush()
  > EOF

Start host daemon with custom sandbox wrapper and allow-cwd restriction:

  $ mkdir -p allowed_dir forbidden_dir
  $ ixtty serve --sandbox-cmd "env IXTTY_SANDBOX_MARKER=enforced" --allow-cwd "$PWD/allowed_dir" | jq -r '[.ok, .result.host_daemon, .result.sandbox.mode] | @tsv'
  true	true	custom

Verify --allow-cwd rejects sessions outside the allowed root:

  $ ixtty open --session bad --cwd "$PWD/forbidden_dir" -- echo nope | jq -r '[.ok, .error.domain, .error.code] | @tsv'
  false	contract	CWD_NOT_ALLOWED

Verify the sandbox wrapper is enforced on spawned sessions (no client flag can disable it):

  $ ixtty open --session envcheck --cwd "$PWD/allowed_dir" -- sh -c 'echo MARKER=$IXTTY_SANDBOX_MARKER' | jq -r '[.ok, (.result.screen | contains("MARKER=enforced")), .result.sandbox.mode] | @tsv'
  true	true	custom
  $ ixtty close --session envcheck | jq -r '[.ok, .result.closed] | @tsv'
  true	true

Drive the interactive TUI end-to-end:

  $ ixtty open --session tui --rows 12 --cols 50 --cwd "$PWD/allowed_dir" -- python3 "$PWD/mini_tui.py" | jq -r '[.ok, .result.running, .result.title, (.result.screen | contains("MENU: Ready"))] | @tsv'
  true	true	MiniTUI	true

  $ ixtty inspect --session tui | jq -r '[.ok, (.result.highlights | length > 0), .result.highlights[0].span.text] | @tsv'
  true	true	MENU: Ready

  $ ixtty send --session tui --enter "hello-world" | jq -r '[.ok, .result.screen_changed] | @tsv'
  true	true

  $ ixtty wait --session tui --text "ECHO:hello-world" --timeout-ms 3000 | jq -r '[.ok, .result.matched] | @tsv'
  true	true

  $ ixtty check --session tui --expect-text "ECHO:hello-world" --forbid-text "CRASH" --expect-running true | jq -r '[.ok, .result.passed] | @tsv'
  true	true

  $ ixtty inspect --session tui --text "ECHO:hello-world" | jq -r '[.ok, .result.match_count, (.result.matches[0].span.attrs | join(","))] | @tsv'
  true	1	bold

  $ ixtty resize --session tui --rows 20 --cols 70 | jq -r '[.ok, .result.rows, .result.cols] | @tsv'
  true	20	70

  $ ixtty wait --session tui --text "RESIZED:20x70" --timeout-ms 3000 | jq -r '[.ok, .result.matched] | @tsv'
  true	true

  $ ixtty handoff --session tui --reason "Need user input" | jq -r '[.ok, .result.handoff, .result.attach_command] | @tsv'
  true	true	ixtty attach --session tui

Verify attach detaches cleanly on Ctrl+] (0x1d) while session stays running:

  $ printf '\035' | ixtty attach --session tui | tr -d '\r' | grep -F "[ixtty: detached from session 'tui']"
  [ixtty: detached from session 'tui']
  $ ixtty status --session tui | jq -r '.result.running'
  true

Verify attach auto-exits when the session process exits, and does not hang on already-exited sessions:

  $ ixtty open --session pin --cwd "$PWD/allowed_dir" -- sh -c 'printf "PIN:\n"; IFS= read -r p; echo "GOT:$p"' | jq -r '.ok'
  true
  $ printf '1234\n' | ixtty attach --session pin | tr -d '\r' | grep -E "GOT:1234|\[ixtty: session 'pin' ended\]" | sort -u
  GOT:1234
  [ixtty: session 'pin' ended]
  $ ixtty attach --session pin </dev/null | tr -d '\r' | grep -oE "\[ixtty: session 'pin' (already exited|ended)\]"
  [ixtty: session 'pin' already exited]
  [ixtty: session 'pin' ended]
  $ ixtty close --session pin | jq -r '.result.closed'
  true

Verify forged unsandboxed open over agent host.sock is strictly rejected:

  $ HOST_SOCK=$(ixtty serve --status | jq -r '.result.socket')
  $ IXTTY_ADMIN_SOCKET="$HOST_SOCK" ixtty open --unsandboxed --session forged --cwd "$PWD/allowed_dir" -- echo pwned | jq -r '[.ok, .error.domain, .error.code] | @tsv'
  false	contract	SANDBOX_BYPASS_DENIED

Verify host admin socket opens a single unsandboxed session WITHOUT interrupting the running sandboxed session:

  $ ixtty open --unsandboxed --session host_unbox --cwd "$PWD/allowed_dir" -- sh -c 'echo UNBOX=${IXTTY_SANDBOX_MARKER:-clean}' | jq -r '[.ok, .result.sandbox.mode, (.result.screen | contains("UNBOX=clean"))] | @tsv'
  true	none	true
  $ ixtty status --session tui | jq -r '[.ok, .result.running, .result.sandbox.mode] | @tsv'
  true	true	custom
  $ ixtty close --session host_unbox | jq -r '[.ok, .result.closed] | @tsv'
  true	true

  $ ixtty send --session tui --enter "quit" | jq -r '.ok'
  true

  $ ixtty wait --session tui --exit --timeout-ms 3000 | jq -r '[.ok, .result.running, .result.exit_code] | @tsv'
  true	false	0

  $ ixtty logs --session tui --tail 5 | jq -r '[.ok, (.result.text | contains("BYE"))] | @tsv'
  true	true

  $ ixtty close --session tui | jq -r '[.ok, .result.closed] | @tsv'
  true	true

Verify stop + immediate restart has no lock race, and --forbid-unsandboxed blocks admin socket:

  $ ixtty serve --stop | jq -r '[.ok, .result.shutdown] | @tsv'
  true	true
  $ ixtty serve --sandbox-cmd "env IXTTY_SANDBOX_MARKER=enforced" --forbid-unsandboxed | jq -r '[.ok, .result.allow_unsandboxed_admin] | @tsv'
  true	false
  $ ixtty open --unsandboxed --session denied -- echo nope | jq -r '[.ok, .error.domain, .error.code] | @tsv'
  false	environment	UNSANDBOXED_REQUIRES_HOST
  $ ixtty serve --stop | jq -r '[.ok, .result.shutdown] | @tsv'
  true	true
  $ ixtty serve --no-sandbox | jq -r '[.ok, .result.sandbox.mode] | @tsv'
  true	none
  $ ixtty serve --stop | jq -r '[.ok, .result.shutdown] | @tsv'
  true	true
