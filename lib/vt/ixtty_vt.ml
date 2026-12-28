open! Core
open Ixtty_core

module type S = sig
  type t

  val backend_name : string
  val create : ?scrollback_lines:int -> rows:int -> cols:int -> unit -> t
  val feed : t -> string -> string
  val resize : t -> rows:int -> cols:int -> unit
  val encode_key : t -> Key_spec.t -> string
  val encode_paste : t -> string -> string
  val snapshot : t -> Screen.snapshot
  val scrollback : t -> max_lines:int -> string list
  val scrollback_total : t -> int
end

module Libvterm : S = struct
  type t

  let backend_name = "libvterm"

  external raw_create : int -> int -> int -> t = "ixtty_vterm_create"
  external raw_feed : t -> string -> unit = "ixtty_vterm_feed"
  external raw_drain_output : t -> string = "ixtty_vterm_drain_output"
  external raw_resize : t -> int -> int -> unit = "ixtty_vterm_resize"
  external raw_key : t -> int -> int -> unit = "ixtty_vterm_key"
  external raw_unichar : t -> int -> int -> unit = "ixtty_vterm_unichar"
  external raw_paste : t -> string -> unit = "ixtty_vterm_paste"

  external raw_meta
    :  t
    -> int * int * int * int * bool * bool * string * int * int * int * int
    = "ixtty_vterm_meta"

  external raw_get_cell : t -> int -> int -> string * int * int * int * int
    = "ixtty_vterm_get_cell"

  external raw_scrollback : t -> int -> string array = "ixtty_vterm_scrollback"

  let create ?(scrollback_lines = 2000) ~rows ~cols () =
    raw_create rows cols scrollback_lines
  ;;

  let feed t bytes =
    raw_feed t bytes;
    raw_drain_output t
  ;;

  let resize t ~rows ~cols = raw_resize t rows cols

  (* VTermModifier bitmask from vterm_keycodes.h *)
  let mods_to_int ~shift ~alt ~ctrl =
    (if shift then 0x01 else 0)
    lor (if alt then 0x02 else 0)
    lor (if ctrl then 0x04 else 0)
  ;;

  (* VTermKey enum values from vterm_keycodes.h *)
  let encode_key t (spec : Key_spec.t) =
    let mods = mods_to_int ~shift:spec.shift ~alt:spec.alt ~ctrl:spec.ctrl in
    let () =
      match spec.key with
      | Enter -> raw_key t 1 mods
      | Tab -> raw_key t 2 mods
      | Backspace -> raw_key t 3 mods
      | Escape -> raw_key t 4 mods
      | Up -> raw_key t 5 mods
      | Down -> raw_key t 6 mods
      | Left -> raw_key t 7 mods
      | Right -> raw_key t 8 mods
      | Insert -> raw_key t 9 mods
      | Delete -> raw_key t 10 mods
      | Home -> raw_key t 11 mods
      | End -> raw_key t 12 mods
      | Page_up -> raw_key t 13 mods
      | Page_down -> raw_key t 14 mods
      | Function n -> raw_key t (256 + n) mods
      | Space -> raw_unichar t 0x20 mods
      | Char cp -> raw_unichar t cp mods
    in
    raw_drain_output t
  ;;

  let encode_paste t text =
    raw_paste t text;
    raw_drain_output t
  ;;

  let decode_color packed =
    if packed < 0
    then Screen.Default
    else
      Screen.Rgb
        { r = (packed lsr 16) land 0xFF
        ; g = (packed lsr 8) land 0xFF
        ; b = packed land 0xFF
        }
  ;;

  let decode_attrs bits =
    { Screen.bold = bits land (1 lsl 0) <> 0
    ; italic = bits land (1 lsl 1) <> 0
    ; blink = bits land (1 lsl 2) <> 0
    ; reverse = bits land (1 lsl 3) <> 0
    ; strike = bits land (1 lsl 4) <> 0
    ; underline = (bits lsr 5) land 0x3
    }
  ;;

  let snapshot t =
    let ( rows
        , cols
        , cur_row
        , cur_col
        , cur_visible
        , alt_screen
        , title
        , mouse_mode
        , bell_count
        , sb_count
        , _sb_total )
      =
      raw_meta t
    in
    let cells =
      Array.init rows ~f:(fun r ->
        Array.init cols ~f:(fun c ->
          let text, width, fg_p, bg_p, attrs_bits = raw_get_cell t r c in
          { Screen.text
          ; width = Int.max 1 width
          ; fg = decode_color fg_p
          ; bg = decode_color bg_p
          ; attrs = decode_attrs attrs_bits
          }))
    in
    let lines = Array.to_list (Array.map cells ~f:Screen.line_of_cells) in
    { Screen.rows
    ; cols
    ; lines
    ; cells
    ; cursor = { row = cur_row; col = cur_col; visible = cur_visible }
    ; alt_screen
    ; title
    ; mouse_mode
    ; bell_count
    ; scrollback_count = sb_count
    }
  ;;

  let scrollback t ~max_lines = Array.to_list (raw_scrollback t max_lines)

  let scrollback_total t =
    let _, _, _, _, _, _, _, _, _, _, sb_total = raw_meta t in
    sb_total
  ;;
end

module Default : S = Libvterm
