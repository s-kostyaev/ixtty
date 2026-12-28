# ixtty

`libvterm`-backed PTY and TUI inspection CLI for AI agents.

`ixtty` runs interactive terminal programs and TUIs inside real POSIX PTYs,
renders terminal state into clean structured screen snapshots through a
swappable VT engine (`libvterm` by default), enforces host-side sandboxing
(`srt`) without allowing the agent to bypass it, and supports interactive user
attach/handoff over a warm Unix-socket daemon.

## Installation

### Homebrew (macOS & Linux, no OCaml required)

```console
brew install s-kostyaev/tap/ixtty
```

### Prebuilt binaries (GitHub Releases, no OCaml required)

Download the archive for your platform (`darwin-arm64` or `linux-x86_64`) from
[GitHub Releases](https://github.com/s-kostyaev/ixtty/releases/latest) —
`libvterm` is statically linked into release binaries so no runtime libraries
are required:

```console
tar -xzf ixtty-v0.1.0-darwin-arm64.tar.gz
install -m 755 ixtty-v0.1.0-darwin-arm64/bin/ixtty /usr/local/bin/ixtty
```

The bundled agent skill is included inside the archive under
`share/ixtty/skills/ixtty` (or `$(brew --prefix)/share/ixtty/skills/ixtty`
when installed via Homebrew).

### Build from source (OCaml >= 5.2, Dune >= 3.18)

System dependency: `libvterm` (`brew install libvterm` on macOS,
`sudo apt-get install libvterm-dev pkg-config` on Debian/Ubuntu).

```console
opam install . --deps-only --with-test
dune build @install
dune runtest
dune install
```

Optional runtime dependency: `srt` (Sandbox Runtime) for host-side command
sandboxing.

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
