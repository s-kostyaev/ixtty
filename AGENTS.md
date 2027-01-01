# AGENTS.md

## Start here

- Read [DESIGN.md](DESIGN.md) before changing CLI commands, daemon protocol,
  VT engine interface, sandbox policy, or session lifecycle. It is the canonical
  architecture document.
- Read [skills/ixtty/SKILL.md](skills/ixtty/SKILL.md) when changing public
  commands, flags, output fields, or the `attach`/`handoff` workflow so the
  bundled skill stays synchronized.

## Build and test

```console
opam install . --deps-only --with-test
dune build @install
dune runtest
```

System dependency: `libvterm` (`brew install libvterm` on macOS,
`apt-get install libvterm-dev pkg-config` on Debian/Ubuntu).

Run `dune build @install` and `dune runtest` before handing off changes. Also
run `make live-test` after touching PTY management, `libvterm` bindings, or
sandbox wrapping.
Run `make lint-ast` to verify AST lint rules and rule tests.

## Git workflow

Commit and push completed stages on a feature branch. Never commit or push
directly to `main`; open a PR after local tests pass.

## Source map

- `lib/core/`: pure OCaml domain types, key parser, screen model, style run
  compression, diffs, highlight detection, sandbox argv builder, bounded
  envelopes, and error classification. No Async, sockets, FFI, or filesystem I/O.
- `lib/vt/`: swappable VT engine signature (`Vt_engine.S`) and `libvterm` C
  stub backend (`vterm_stubs.c` + `config/discover.ml`).
- `lib/pty/`: POSIX PTY spawn/resize/killpg/waitpid and raw TTY helpers
  (`pty_stubs.c`).
- `lib/protocol/`: versioned JSON request/response protocol (`ixtty.v1`)
  between CLI and daemon. Intentionally exposes no sandbox-override fields.
- `lib/daemon/`: per-session and multi-session host daemon (`ixtty serve`),
  background PTY drain loop, DSR/DA terminal response forwarding, wait
  notifications, host-enforced sandbox policy, and interactive `attach` bridge.
- `bin/`: public CLI (`ixtty`).
- `skills/ixtty/`: bundled progressive-disclosure agent skill installed to
  `share/ixtty/skills/ixtty`.
- `test/`: `ppx_expect` unit tests for `ixtty_core` and `ixtty_vt`, cram
  end-to-end tests (`test/cli.t`), and live smoke harness (`test/live/`).

## Engineering constraints

- Use the Jane Street ecosystem (`Core`, `Core_unix`, `Async`, `Async_unix`,
  `ppx_jane`) plus `Yojson`.
- Keep `lib/core/` pure (no Async, FFI, clocks, processes, or filesystem calls).
- Keep the VT engine behind `Vt_engine.S` so `libvterm` can be replaced or
  paired with an alternative engine without changing CLI, protocol, or daemon.
- Preserve the sandbox invariant: only the host user starting `ixtty serve`
  controls `--sandbox` / `--allow-cwd`; neither CLI client flags nor `ixtty.v1`
  protocol messages may weaken or disable it.
- Keep every CLI response a bounded JSON envelope (`ok`/`result`/`error`/`next`)
  with explicit failure domains (`contract`, `environment`, `target`, `timeout`,
  `protocol`).
- Do not edit `ixtty.opam`; Dune generates it from `dune-project`.
- Update [DESIGN.md](DESIGN.md) when an architectural decision changes.
