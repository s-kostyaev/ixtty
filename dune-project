(lang dune 3.18)

(name ixtty)

(version 0.1.0)

(generate_opam_files true)

(source
 (github s-kostyaev/ixtty))

(authors "Sergey Kostyaev")

(maintainers "Sergey Kostyaev <sskostyaev@gmail.com>")

(license MIT)

(package
 (name ixtty)
 (synopsis "libvterm-backed PTY and TUI inspection CLI for AI agents")
 (description
  "ixtty runs interactive terminal and TUI applications inside real POSIX PTYs rendered through a swappable VT engine (libvterm by default), giving AI agents clean screen snapshots, style/color inspection, structured keyboard input, event-driven waits, deterministic checks, host-side sandbox enforcement (srt), and interactive user attach/handoff over compact JSON envelopes.")
 (depends
  (ocaml (>= 5.2))
  (dune (>= 3.18))
  dune-configurator
  core
  core_unix
  async
  async_unix
  yojson
  ppx_jane
  (ppx_expect :with-test)))
