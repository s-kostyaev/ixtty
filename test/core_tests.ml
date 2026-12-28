open! Core
open Ixtty_core

let%expect_test "key spec parsing" =
  let cases =
    [ "Enter"
    ; "Ctrl+c"
    ; "C-x"
    ; "M-x"
    ; "Shift+Tab"
    ; "BackTab"
    ; "Ctrl+Shift+Up"
    ; "F12"
    ; "Space"
    ; "q"
    ; "ж"
    ; "Ctrl+BogusKey"
    ; "BogusMod+a"
    ]
  in
  List.iter cases ~f:(fun s ->
    match Key_spec.parse s with
    | Ok k -> printf "%s -> %s\n" s (Key_spec.to_string k)
    | Error e -> printf "%s -> ERROR: %s\n" s e);
  [%expect
    {|
    Enter -> Enter
    Ctrl+c -> Ctrl+c
    C-x -> Ctrl+x
    M-x -> Alt+x
    Shift+Tab -> Shift+Tab
    BackTab -> Shift+Tab
    Ctrl+Shift+Up -> Ctrl+Shift+Up
    F12 -> F12
    Space -> Space
    q -> q
    ж -> ж
    Ctrl+BogusKey -> ERROR: Unknown key: BogusKey
    BogusMod+a -> ERROR: Unknown modifier 'bogusmod' in key 'BogusMod+a'
    |}]
;;

let%expect_test "sandbox policy resolution and allow-cwd boundary" =
  let show_res name ?(cmd = [ "python3"; "-c"; "print('a $b')" ]) r =
    match r with
    | Ok resolved ->
      printf
        "%s: mode=%s argv=%s\n"
        name
        resolved.Sandbox_policy.mode_name
        (String.concat ~sep:" | " (Sandbox_policy.wrap_argv resolved ~cmd))
    | Error e -> printf "%s: ERROR: %s\n" name e
  in
  show_res
    "auto-with-srt"
    (Sandbox_policy.resolve ~mode:Auto ~srt_path:(Some "/opt/homebrew/bin/srt") ~srt_settings:None);
  show_res
    "auto-with-settings"
    (Sandbox_policy.resolve
       ~mode:Auto
       ~srt_path:(Some "/usr/bin/srt")
       ~srt_settings:(Some "/etc/srt.json"));
  show_res
    "auto-without-srt"
    (Sandbox_policy.resolve ~mode:Auto ~srt_path:None ~srt_settings:None);
  show_res
    "srt-missing"
    (Sandbox_policy.resolve ~mode:Srt ~srt_path:None ~srt_settings:None);
  show_res
    "none"
    (Sandbox_policy.resolve ~mode:None_mode ~srt_path:(Some "/usr/bin/srt") ~srt_settings:None);
  show_res
    "custom"
    (Sandbox_policy.resolve
       ~mode:(Custom [ "env"; "FOO=1" ])
       ~srt_path:None
       ~srt_settings:None);
  let check_cwd cwd =
    match Sandbox_policy.check_cwd_allowed ~allow_roots:[ "/tmp/repo" ] ~cwd with
    | Ok () -> printf "cwd %s -> ALLOWED\n" cwd
    | Error _ -> printf "cwd %s -> DENIED\n" cwd
  in
  check_cwd "/tmp/repo";
  check_cwd "/tmp/repo/sub";
  check_cwd "/tmp/repo2";
  check_cwd "/etc";
  [%expect
    {|
    auto-with-srt: mode=srt argv=/opt/homebrew/bin/srt | -c | exec 'python3' '-c' 'print('\''a $b'\'')'
    auto-with-settings: mode=srt argv=/usr/bin/srt | -s | /etc/srt.json | -c | exec 'python3' '-c' 'print('\''a $b'\'')'
    auto-without-srt: mode=none argv=python3 | -c | print('a $b')
    srt-missing: ERROR: Sandbox mode 'srt' requested, but 'srt' was not found on PATH. Install srt or start with --sandbox none.
    none: mode=none argv=python3 | -c | print('a $b')
    custom: mode=custom argv=env | FOO=1 | python3 | -c | print('a $b')
    cwd /tmp/repo -> ALLOWED
    cwd /tmp/repo/sub -> ALLOWED
    cwd /tmp/repo2 -> DENIED
    cwd /etc -> DENIED
    |}]
;;

let%expect_test "screen diff and byte ring" =
  let d =
    Screen.diff
      ~prev:[ "line0"; "line1"; "line2" ]
      ~curr:[ "line0"; "line1-edited"; "line2"; "line3" ]
  in
  List.iter d ~f:(fun (r, s) -> printf "%d: %s\n" r s);
  let ring = Byte_ring.create ~max_bytes:256 in
  let s1 = Byte_ring.push ring "abc" in
  let _s2 = Byte_ring.push ring "def" in
  printf "since s1: %s\n" (Byte_ring.concat_since ring ~after_seq:s1);
  printf "escaped: %s\n" (Bounds.escape_raw_bytes "\x1b[31mhi\r\n");
  [%expect
    {|
    1: line1-edited
    3: line3
    since s1: def
    escaped: \x1b[31mhi\r\n
    |}]
;;

let%expect_test "ensure_allow_pty_json injects allowPty unless explicitly set" =
  let show label raw =
    match Sandbox_policy.ensure_allow_pty_json raw with
    | Error _ -> printf "%s: ERROR\n" label
    | Ok s ->
      let json = Yojson.Safe.from_string s in
      printf "%s: %s\n" label (Yojson.Safe.to_string json)
  in
  show "empty" "{}";
  show "existing" {|{"network":{"allowLocalBinding":true}}|};
  show "explicit-false" {|{"allowPty":false}|};
  show "explicit-true" {|{"allowPty":true}|};
  show "invalid" "not json";
  [%expect
    {|
    empty: {"allowPty":true}
    existing: {"network":{"allowLocalBinding":true},"allowPty":true}
    explicit-false: {"allowPty":false}
    explicit-true: {"allowPty":true}
    invalid: ERROR
    |}]
;;
