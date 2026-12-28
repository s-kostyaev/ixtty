open! Core
open Ixtty_core

let%expect_test "libvterm rendering, colors, title, alt-screen, highlights" =
  let vt = Ixtty_vt.Default.create ~rows:6 ~cols:40 () in
  let _ =
    Ixtty_vt.Default.feed
      vt
      "\x1b]0;Demo TUI\x07Hello \x1b[1;38;2;255;0;0mRED\x1b[0m\r\n\x1b[7m> Selected item\x1b[0m\x07"
  in
  let snap = Ixtty_vt.Default.snapshot vt in
  printf "title=%s alt=%b bell=%d cursor=(%d,%d)\n"
    snap.title snap.alt_screen snap.bell_count snap.cursor.row snap.cursor.col;
  List.iteri snap.lines ~f:(fun i l ->
    if not (String.is_empty l) then printf "row %d: %s\n" i l);
  List.iter (Screen.detect_highlights snap) ~f:(fun (r, sp) ->
    printf "highlight row=%d col=%d text=%S fg=%s attrs=%s\n"
      r sp.col sp.text
      (Option.value sp.fg ~default:"default")
      (String.concat ~sep:"," sp.attrs));
  (* Switch to alt screen and back *)
  ignore (Ixtty_vt.Default.feed vt "\x1b[?1049h\x1b[HALT CONTENT" : string);
  let snap_alt = Ixtty_vt.Default.snapshot vt in
  printf "in-alt=%b row0=%S\n" snap_alt.alt_screen (List.hd_exn snap_alt.lines);
  ignore (Ixtty_vt.Default.feed vt "\x1b[?1049l" : string);
  let snap_back = Ixtty_vt.Default.snapshot vt in
  printf "back-alt=%b row0=%S\n" snap_back.alt_screen (List.hd_exn snap_back.lines);
  [%expect
    {|
    title=Demo TUI alt=false bell=1 cursor=(1,15)
    row 0: Hello RED
    row 1: > Selected item
    highlight row=0 col=6 text="RED" fg=#ff0000 attrs=bold
    highlight row=1 col=0 text="> Selected item" fg=default attrs=reverse
    in-alt=true row0="ALT CONTENT"
    back-alt=false row0="Hello RED"
    |}]
;;

let%expect_test "libvterm DSR reply, keyboard encoding, scrollback, UTF-8" =
  let vt = Ixtty_vt.Default.create ~scrollback_lines:50 ~rows:4 ~cols:30 () in
  ignore (Ixtty_vt.Default.feed vt "Привет 世界\r\n" : string);
  let dsr_reply = Ixtty_vt.Default.feed vt "\x1b[6n" in
  printf "dsr=%s\n" (Bounds.escape_raw_bytes dsr_reply);
  let snap = Ixtty_vt.Default.snapshot vt in
  printf "row0=%s\n" (List.hd_exn snap.lines);
  (* Push lines into scrollback *)
  for i = 1 to 6 do
    ignore (Ixtty_vt.Default.feed vt (sprintf "line-%d\r\n" i) : string)
  done;
  let sb = Ixtty_vt.Default.scrollback vt ~max_lines:10 in
  printf "scrollback=%s\n" (String.concat ~sep:" | " sb);
  (* Keyboard encoding: Ctrl+c, normal Up vs DECCKM application Up, bracketed paste *)
  let ctrl_c =
    Ixtty_vt.Default.encode_key vt (Result.ok_or_failwith (Key_spec.parse "Ctrl+c"))
  in
  let up_normal =
    Ixtty_vt.Default.encode_key vt (Result.ok_or_failwith (Key_spec.parse "Up"))
  in
  ignore (Ixtty_vt.Default.feed vt "\x1b[?1h\x1b[?2004h" : string);
  let up_app =
    Ixtty_vt.Default.encode_key vt (Result.ok_or_failwith (Key_spec.parse "Up"))
  in
  let pasted = Ixtty_vt.Default.encode_paste vt "hello" in
  printf "ctrl_c=%s up_normal=%s up_app=%s paste=%s\n"
    (Bounds.escape_raw_bytes ctrl_c)
    (Bounds.escape_raw_bytes up_normal)
    (Bounds.escape_raw_bytes up_app)
    (Bounds.escape_raw_bytes pasted);
  [%expect
    {|
    dsr=\x1b[2;1R
    row0=Привет 世界
    scrollback=Привет 世界 | line-1 | line-2 | line-3
    ctrl_c=\x03 up_normal=\x1b[A up_app=\x1bOA paste=\x1b[200~hello\x1b[201~
    |}]
;;
