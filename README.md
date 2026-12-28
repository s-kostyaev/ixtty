# ixtty

`libvterm`-backed PTY and TUI inspection CLI for AI agents.

`ixtty` runs interactive terminal programs and TUIs inside real POSIX PTYs,
renders terminal state into clean structured screen snapshots through a
swappable VT engine (`libvterm` by default), enforces host-side sandboxing
(`srt`) without allowing the agent to bypass it, and supports interactive user
attach/handoff over a warm Unix-socket daemon.

## Requirements

- OCaml >= 5.2, Dune >= 3.18
- `libvterm`:
  - macOS: `brew install libvterm`
  - Debian/Ubuntu: `sudo apt-get install libvterm-dev pkg-config`
- Optional: `srt` (Sandbox Runtime) for host-side command sandboxing

## Build and install

```console
opam install . --deps-only --with-test
dune build @install
dune runtest
dune install
```

## Quick start

```console
# Optional: start host daemon outside sandbox (auto-wraps commands in srt if installed)
ixtty serve

# Opt out of srt explicitly on the host if desired
ixtty serve --no-sandbox

# Open an interactive command in a PTY
ixtty open --session demo -- python3 -q

# Send input and inspect the rendered terminal screen
ixtty send --session demo --enter "print(6 * 7)"
ixtty wait --session demo --text "42"
ixtty screen --session demo

# Inspect styled highlights, resize, verify assertions, close
ixtty screen --session demo --format styled
ixtty resize --session demo --rows 30 --cols 100
ixtty check --session demo --expect-text "42"
ixtty close --session demo
```

See [DESIGN.md](DESIGN.md) for architecture details and
[skills/ixtty/SKILL.md](skills/ixtty/SKILL.md) for the bundled agent skill.
