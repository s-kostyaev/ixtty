open! Core

module Error_domain = struct
  type t =
    | Contract
    | Environment
    | Target
    | Timeout
    | Protocol
  [@@deriving sexp, compare, equal]

  let to_string = function
    | Contract -> "contract"
    | Environment -> "environment"
    | Target -> "target"
    | Timeout -> "timeout"
    | Protocol -> "protocol"
  ;;

  let of_string = function
    | "contract" -> Ok Contract
    | "environment" -> Ok Environment
    | "target" -> Ok Target
    | "timeout" -> Ok Timeout
    | "protocol" -> Ok Protocol
    | other -> Error (sprintf "Unknown error domain: %s" other)
  ;;
end

module Envelope = struct
  type error_body =
    { domain : Error_domain.t
    ; code : string
    ; message : string
    ; details : Yojson.Safe.t option
    }

  type t =
    | Ok of
        { result : Yojson.Safe.t
        ; next : string option
        }
    | Err of
        { error : error_body
        ; next : string option
        }

  let success ?next result = Ok { result; next }

  let failure ?next ?details ~domain ~code ~message () =
    Err { error = { domain; code; message; details }; next }
  ;;

  let is_ok = function
    | Ok _ -> true
    | Err _ -> false
  ;;

  let to_yojson = function
    | Ok { result; next } ->
      let fields = [ "ok", `Bool true; "result", result ] in
      let fields =
        match next with
        | Some n -> fields @ [ "next", `String n ]
        | None -> fields
      in
      `Assoc fields
    | Err { error; next } ->
      let err_fields =
        [ "domain", `String (Error_domain.to_string error.domain)
        ; "code", `String error.code
        ; "message", `String error.message
        ]
      in
      let err_fields =
        match error.details with
        | Some d -> err_fields @ [ "details", d ]
        | None -> err_fields
      in
      let fields = [ "ok", `Bool false; "error", `Assoc err_fields ] in
      let fields =
        match next with
        | Some n -> fields @ [ "next", `String n ]
        | None -> fields
      in
      `Assoc fields
  ;;

  let to_json_string t = Yojson.Safe.to_string (to_yojson t)
end

module Bounds = struct
  let truncate_bytes ~max_bytes s =
    let max_bytes = Int.max 0 max_bytes in
    if String.length s <= max_bytes
    then s, false
    else (
      let suffix = "...[truncated]" in
      if max_bytes <= String.length suffix
      then String.prefix s max_bytes, true
      else String.prefix s (max_bytes - String.length suffix) ^ suffix, true)
  ;;

  let truncate_lines ~max_lines lines =
    let max_lines = Int.max 0 max_lines in
    let len = List.length lines in
    if len <= max_lines
    then lines, false
    else List.take lines max_lines, true
  ;;

  let tail_lines ~count lines =
    let count = Int.max 0 count in
    let len = List.length lines in
    if len <= count then lines else List.drop lines (len - count)
  ;;

  let escape_raw_bytes s =
    let buf = Buffer.create (String.length s * 2) in
    String.iter s ~f:(fun c ->
      match c with
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\x1b' -> Buffer.add_string buf "\\x1b"
      | c ->
        let code = Char.to_int c in
        if code >= 0x20 && code <= 0x7e
        then Buffer.add_char buf c
        else Buffer.add_string buf (sprintf "\\x%02x" code));
    Buffer.contents buf
  ;;
end

module Session_slug = struct
  let sanitize raw =
    let trimmed = String.strip raw in
    if String.is_empty trimmed
    then "default"
    else (
      let buf = Buffer.create (String.length trimmed) in
      String.iter trimmed ~f:(fun c ->
        if Char.is_alphanum c || Char.equal c '-' || Char.equal c '_'
        then Buffer.add_char buf c
        else Buffer.add_char buf '_');
      let s = Buffer.contents buf in
      let s = if String.length s > 48 then String.prefix s 48 else s in
      if String.is_empty s then "default" else s)
  ;;
end

module Key_spec = struct
  type base_key =
    | Enter
    | Tab
    | Backspace
    | Escape
    | Space
    | Up
    | Down
    | Left
    | Right
    | Insert
    | Delete
    | Home
    | End
    | Page_up
    | Page_down
    | Function of int
    | Char of int (* Unicode codepoint *)
  [@@deriving sexp, compare, equal]

  type t =
    { key : base_key
    ; shift : bool
    ; alt : bool
    ; ctrl : bool
    }
  [@@deriving sexp, compare, equal]

  let decode_single_utf8 s =
    let len = String.length s in
    if len = 0
    then None
    else (
      let d = Stdlib.String.get_utf_8_uchar s 0 in
      let ulen = Stdlib.Uchar.utf_decode_length d in
      if Stdlib.Uchar.utf_decode_is_valid d && ulen = len
      then Some (Stdlib.Uchar.to_int (Stdlib.Uchar.utf_decode_uchar d))
      else None)
  ;;

  let parse_base token =
    match String.lowercase token with
    | "enter" | "return" | "cr" -> Ok (Enter, false)
    | "tab" -> Ok (Tab, false)
    | "backtab" | "btab" -> Ok (Tab, true)
    | "backspace" | "bs" | "bspace" -> Ok (Backspace, false)
    | "escape" | "esc" -> Ok (Escape, false)
    | "space" | "spc" -> Ok (Space, false)
    | "up" -> Ok (Up, false)
    | "down" -> Ok (Down, false)
    | "left" -> Ok (Left, false)
    | "right" -> Ok (Right, false)
    | "insert" | "ins" -> Ok (Insert, false)
    | "delete" | "del" -> Ok (Delete, false)
    | "home" -> Ok (Home, false)
    | "end" -> Ok (End, false)
    | "pageup" | "pgup" | "page_up" -> Ok (Page_up, false)
    | "pagedown" | "pgdn" | "page_down" -> Ok (Page_down, false)
    | lower when String.is_prefix lower ~prefix:"f" && String.length lower >= 2 ->
      let rest = String.drop_prefix lower 1 in
      (match Int.of_string_opt rest with
       | Some n when n >= 1 && n <= 24 -> Ok (Function n, false)
       | _ ->
         (match decode_single_utf8 token with
          | Some cp -> Ok (Char cp, false)
          | None -> Error (sprintf "Unknown key: %s" token)))
    | _ ->
      (match decode_single_utf8 token with
       | Some cp -> Ok (Char cp, false)
       | None -> Error (sprintf "Unknown key: %s" token))
  ;;

  let split_spec spec =
    let s = String.strip spec in
    if String.is_empty s
    then []
    else if String.equal s "+" || String.equal s "-"
    then [ s ]
    else (
      (* Support both Ctrl+Shift+Up and Emacs-style C-x / M-x / C-M-x / S-Tab *)
      let has_plus = String.contains s '+' in
      let sep = if has_plus then '+' else '-' in
      (* Preserve a trailing literal separator such as Ctrl++ or Ctrl-- *)
      let rec loop acc i start =
        if i >= String.length s
        then (
          let part = String.sub s ~pos:start ~len:(i - start) in
          List.rev (part :: acc))
        else if Char.equal s.[i] sep && i > start && i < String.length s - 1
        then (
          let part = String.sub s ~pos:start ~len:(i - start) in
          loop (part :: acc) (i + 1) (i + 1))
        else loop acc (i + 1) start
      in
      let parts = loop [] 0 0 in
      (* If using '-' and first part isn't a modifier, treat whole string as base token *)
      if (not has_plus) && List.length parts > 1
      then (
        let first = String.lowercase (List.hd_exn parts) in
        match first with
        | "c" | "ctrl" | "control" | "m" | "meta" | "alt" | "a" | "s" | "shift" -> parts
        | _ -> [ s ])
      else parts)
  ;;

  let parse spec =
    let parts = split_spec spec in
    match List.rev parts with
    | [] -> Error "Empty key specification"
    | base_tok :: rev_mods ->
      let mods = List.rev rev_mods in
      let rec parse_mods ~shift ~alt ~ctrl = function
        | [] -> Ok (shift, alt, ctrl)
        | m :: rest ->
          (match String.lowercase m with
           | "c" | "ctrl" | "control" -> parse_mods ~shift ~alt ~ctrl:true rest
           | "a" | "alt" | "m" | "meta" -> parse_mods ~shift ~alt:true ~ctrl rest
           | "s" | "shift" -> parse_mods ~shift:true ~alt ~ctrl rest
           | other -> Error (sprintf "Unknown modifier '%s' in key '%s'" other spec))
      in
      (match parse_mods ~shift:false ~alt:false ~ctrl:false mods with
       | Error e -> Error e
       | Ok (shift, alt, ctrl) ->
         (match parse_base base_tok with
          | Error e -> Error e
          | Ok (key, implied_shift) ->
            Ok { key; shift = shift || implied_shift; alt; ctrl }))
  ;;

  let to_string { key; shift; alt; ctrl } =
    let mods =
      List.filter_opt
        [ (if ctrl then Some "Ctrl" else None)
        ; (if alt then Some "Alt" else None)
        ; (if shift then Some "Shift" else None)
        ]
    in
    let base =
      match key with
      | Enter -> "Enter"
      | Tab -> "Tab"
      | Backspace -> "Backspace"
      | Escape -> "Escape"
      | Space -> "Space"
      | Up -> "Up"
      | Down -> "Down"
      | Left -> "Left"
      | Right -> "Right"
      | Insert -> "Insert"
      | Delete -> "Delete"
      | Home -> "Home"
      | End -> "End"
      | Page_up -> "PageUp"
      | Page_down -> "PageDown"
      | Function n -> sprintf "F%d" n
      | Char cp ->
        let buf = Stdlib.Buffer.create 4 in
        Stdlib.Buffer.add_utf_8_uchar buf (Stdlib.Uchar.of_int cp);
        Stdlib.Buffer.contents buf
    in
    String.concat ~sep:"+" (mods @ [ base ])
  ;;
end

module Screen = struct
  type rgb =
    { r : int
    ; g : int
    ; b : int
    }
  [@@deriving sexp, compare, equal]

  type color =
    | Default
    | Rgb of rgb
  [@@deriving sexp, compare, equal]

  let color_to_hex = function
    | Default -> None
    | Rgb { r; g; b } -> Some (sprintf "#%02x%02x%02x" r g b)
  ;;

  type attrs =
    { bold : bool
    ; underline : int
    ; italic : bool
    ; blink : bool
    ; reverse : bool
    ; strike : bool
    }
  [@@deriving sexp, compare, equal]

  let default_attrs =
    { bold = false
    ; underline = 0
    ; italic = false
    ; blink = false
    ; reverse = false
    ; strike = false
    }
  ;;

  let attrs_to_list a =
    List.filter_opt
      [ (if a.bold then Some "bold" else None)
      ; (if a.italic then Some "italic" else None)
      ; (if a.underline > 0 then Some "underline" else None)
      ; (if a.reverse then Some "reverse" else None)
      ; (if a.strike then Some "strike" else None)
      ; (if a.blink then Some "blink" else None)
      ]
  ;;

  type cell =
    { text : string
    ; width : int
    ; fg : color
    ; bg : color
    ; attrs : attrs
    }
  [@@deriving sexp, compare, equal]

  let is_styled_cell c =
    (not (equal_color c.fg Default))
    || (not (equal_color c.bg Default))
    || not (equal_attrs c.attrs default_attrs)
  ;;

  type cursor =
    { row : int
    ; col : int
    ; visible : bool
    }
  [@@deriving sexp, compare, equal]

  let cursor_to_yojson c =
    `Assoc
      [ "row", `Int c.row; "col", `Int c.col; "visible", `Bool c.visible ]
  ;;

  type styled_span =
    { col : int
    ; text : string
    ; fg : string option
    ; bg : string option
    ; attrs : string list
    }
  [@@deriving sexp, compare, equal]

  let styled_span_to_yojson s =
    let fields = [ "col", `Int s.col; "text", `String s.text ] in
    let fields =
      match s.fg with
      | Some fg -> fields @ [ "fg", `String fg ]
      | None -> fields
    in
    let fields =
      match s.bg with
      | Some bg -> fields @ [ "bg", `String bg ]
      | None -> fields
    in
    let fields =
      if List.is_empty s.attrs
      then fields
      else fields @ [ "attrs", `List (List.map s.attrs ~f:(fun a -> `String a)) ]
    in
    `Assoc fields
  ;;

  type snapshot =
    { rows : int
    ; cols : int
    ; lines : string list
    ; cells : cell array array
    ; cursor : cursor
    ; alt_screen : bool
    ; title : string
    ; mouse_mode : int
    ; bell_count : int
    ; scrollback_count : int
    }

  let rstrip_spaces s = String.rstrip s ~drop:(fun c -> Char.equal c ' ')

  let line_of_cells (row_cells : cell array) =
    let buf = Buffer.create (Array.length row_cells) in
    let len = Array.length row_cells in
    let i = ref 0 in
    while !i < len do
      let c = row_cells.(!i) in
      if String.is_empty c.text then Buffer.add_char buf ' ' else Buffer.add_string buf c.text;
      let step = Int.max 1 c.width in
      i := !i + step
    done;
    rstrip_spaces (Buffer.contents buf)
  ;;

  let plain_text (snap : snapshot) = String.concat ~sep:"\n" snap.lines

  let diff ~prev ~curr =
    let max_len = Int.max (List.length prev) (List.length curr) in
    let prev_arr = Array.of_list prev in
    let curr_arr = Array.of_list curr in
    List.init max_len ~f:(fun row ->
      let p = if row < Array.length prev_arr then prev_arr.(row) else "" in
      let c = if row < Array.length curr_arr then curr_arr.(row) else "" in
      if String.equal p c then None else Some (row, c))
    |> List.filter_opt
  ;;

  let styled_spans_of_row (row_cells : cell array) =
    let len = Array.length row_cells in
    let spans = ref [] in
    let i = ref 0 in
    while !i < len do
      let c = row_cells.(!i) in
      let style_key (cell : cell) = cell.fg, cell.bg, cell.attrs in
      if is_styled_cell c
      then (
        let start_col = !i in
        let key = style_key c in
        let buf = Buffer.create 32 in
        while
          !i < len
          &&
          let cur = row_cells.(!i) in
          let fg, bg, attrs = key in
          equal_color cur.fg fg
          && equal_color cur.bg bg
          && equal_attrs cur.attrs attrs
        do
          let cur = row_cells.(!i) in
          if String.is_empty cur.text
          then Buffer.add_char buf ' '
          else Buffer.add_string buf cur.text;
          i := !i + Int.max 1 cur.width
        done;
        let raw_text = Buffer.contents buf in
        (* Skip pure trailing spaces unless they have an explicit background or reverse video *)
        let has_bg = (not (equal_color c.bg Default)) || c.attrs.reverse in
        let text = if has_bg then raw_text else rstrip_spaces raw_text in
        if not (String.is_empty text)
        then
          spans
          := { col = start_col
             ; text
             ; fg = color_to_hex c.fg
             ; bg = color_to_hex c.bg
             ; attrs = attrs_to_list c.attrs
             }
             :: !spans)
      else i := !i + Int.max 1 c.width
    done;
    List.rev !spans
  ;;

  let styled_lines (snap : snapshot) =
    Array.to_list snap.cells
    |> List.filter_mapi ~f:(fun row row_cells ->
      let spans = styled_spans_of_row row_cells in
      if List.is_empty spans then None else Some (row, spans))
  ;;

  let detect_highlights (snap : snapshot) =
    Array.to_list snap.cells
    |> List.concat_mapi ~f:(fun row row_cells ->
      styled_spans_of_row row_cells
      |> List.filter_map ~f:(fun span ->
        let is_reverse = List.mem span.attrs "reverse" ~equal:String.equal in
        let has_bg = Option.is_some span.bg in
        let is_bold_colored =
          Option.is_some span.fg && List.mem span.attrs "bold" ~equal:String.equal
        in
        if is_reverse || has_bg || is_bold_colored
        then Some (row, span)
        else None))
  ;;

  let find_text (snap : snapshot) ~needle =
    if String.is_empty needle
    then []
    else
      List.concat_mapi snap.lines ~f:(fun row line ->
        let rec search pos acc =
          match String.substr_index line ~pos ~pattern:needle with
          | None -> List.rev acc
          | Some idx ->
            (* Map byte index in line to column approximately; ASCII exact, UTF-8 safe fallback *)
            let col =
              if row < Array.length snap.cells
              then (
                let row_cells = snap.cells.(row) in
                let byte_acc = ref 0 in
                let c = ref 0 in
                let found_col = ref idx in
                let done_ = ref false in
                while !c < Array.length row_cells && not !done_ do
                  if !byte_acc >= idx
                  then (
                    found_col := !c;
                    done_ := true)
                  else (
                    let cell = row_cells.(!c) in
                    let blen = if String.is_empty cell.text then 1 else String.length cell.text in
                    byte_acc := !byte_acc + blen;
                    c := !c + Int.max 1 cell.width)
                done;
                !found_col)
              else idx
            in
            let cell =
              if row < Array.length snap.cells && col < Array.length snap.cells.(row)
              then Some snap.cells.(row).(col)
              else None
            in
            let span =
              match cell with
              | Some c ->
                { col
                ; text = needle
                ; fg = color_to_hex c.fg
                ; bg = color_to_hex c.bg
                ; attrs = attrs_to_list c.attrs
                }
              | None -> { col; text = needle; fg = None; bg = None; attrs = [] }
            in
            search (idx + String.length needle) ((row, col, span) :: acc)
        in
        search 0 [])
  ;;

  let truncated_rows (snap : snapshot) =
    Array.to_list snap.cells
    |> List.filter_mapi ~f:(fun row row_cells ->
      let len = Array.length row_cells in
      if len = 0
      then None
      else (
        let last = row_cells.(len - 1) in
        let text = String.strip last.text in
        (* Ignore common box-drawing border characters *)
        let is_border =
          List.mem
            [ "│"; "║"; "┃"; "┐"; "┘"; "┤"; "╮"; "╯"; "╣"; "|"; "+"; "]" ]
            text
            ~equal:String.equal
        in
        if (not (String.is_empty text)) && not is_border then Some row else None))
  ;;

  let cell_to_yojson ~row ~col (c : cell) =
    let fields =
      [ "row", `Int row
      ; "col", `Int col
      ; "text", `String (if String.is_empty c.text then " " else c.text)
      ; "width", `Int c.width
      ]
    in
    let fields =
      match color_to_hex c.fg with
      | Some fg -> fields @ [ "fg", `String fg ]
      | None -> fields
    in
    let fields =
      match color_to_hex c.bg with
      | Some bg -> fields @ [ "bg", `String bg ]
      | None -> fields
    in
    let attrs = attrs_to_list c.attrs in
    let fields =
      if List.is_empty attrs
      then fields
      else fields @ [ "attrs", `List (List.map attrs ~f:(fun a -> `String a)) ]
    in
    `Assoc fields
  ;;
end

module Sandbox_policy = struct
  type mode =
    | Auto
    | Srt
    | None_mode
    | Custom of string list
  [@@deriving sexp, compare, equal]

  type strategy =
    | Direct
    | Srt_c of
        { bin : string
        ; settings : string option
        }
    | Prefix of string list
  [@@deriving sexp, compare, equal]

  type resolved =
    { mode_name : string
    ; strategy : strategy
    }
  [@@deriving sexp, compare, equal]

  let parse_mode = function
    | "auto" -> Ok Auto
    | "srt" -> Ok Srt
    | "none" | "off" -> Ok None_mode
    | other -> Error (sprintf "Invalid --sandbox mode '%s' (expected auto, srt, or none)" other)
  ;;

  let resolve ~mode ~srt_path ~srt_settings =
    match mode with
    | None_mode -> Ok { mode_name = "none"; strategy = Direct }
    | Custom argv ->
      if List.is_empty argv
      then Error "--sandbox-cmd must not be empty"
      else Ok { mode_name = "custom"; strategy = Prefix argv }
    | Srt ->
      (match srt_path with
       | None ->
         Error
           "Sandbox mode 'srt' requested, but 'srt' was not found on PATH. Install srt or start \
            with --sandbox none."
       | Some bin -> Ok { mode_name = "srt"; strategy = Srt_c { bin; settings = srt_settings } })
    | Auto ->
      (match srt_path with
       | None -> Ok { mode_name = "none"; strategy = Direct }
       | Some bin -> Ok { mode_name = "srt"; strategy = Srt_c { bin; settings = srt_settings } })
  ;;

  let posix_single_quote s =
    let buf = Buffer.create (String.length s + 2) in
    Buffer.add_char buf '\'';
    String.iter s ~f:(fun c ->
      if Char.equal c '\''
      then Buffer.add_string buf "'\\''"
      else Buffer.add_char buf c);
    Buffer.add_char buf '\'';
    Buffer.contents buf
  ;;

  let shell_exec_string cmd =
    "exec " ^ String.concat ~sep:" " (List.map cmd ~f:posix_single_quote)
  ;;

  let ensure_allow_pty_json raw =
    try
      match Yojson.Safe.from_string raw with
      | `Assoc fields ->
        let fields =
          if List.Assoc.mem fields "allowPty" ~equal:String.equal
          then fields
          else fields @ [ "allowPty", `Bool true ]
        in
        Ok (Yojson.Safe.pretty_to_string (`Assoc fields) ^ "\n")
      | _ -> Error "srt settings JSON must be an object"
    with
    | exn -> Error (Exn.to_string exn)
  ;;

  let wrap_argv resolved ~cmd =
    match resolved.strategy with
    | Direct -> cmd
    | Prefix prefix -> prefix @ cmd
    | Srt_c { bin; settings } ->
      let settings_args =
        match settings with
        | Some p -> [ "-s"; p ]
        | None -> []
      in
      [ bin ] @ settings_args @ [ "-c"; shell_exec_string cmd ]
  ;;

  let prefix_preview resolved =
    match resolved.strategy with
    | Direct -> []
    | Prefix p -> p
    | Srt_c { bin; settings } ->
      let s =
        match settings with
        | Some p -> [ "-s"; p ]
        | None -> []
      in
      [ bin ] @ s @ [ "-c" ]
  ;;

  let to_yojson resolved =
    `Assoc
      [ "mode", `String resolved.mode_name
      ; "prefix", `List (List.map (prefix_preview resolved) ~f:(fun s -> `String s))
      ]
  ;;

  let normalize_dir p =
    let stripped = String.rstrip p ~drop:(Char.equal '/') in
    if String.is_empty stripped then "/" else stripped
  ;;

  let check_cwd_allowed ~allow_roots ~cwd =
    if List.is_empty allow_roots
    then Ok ()
    else (
      let norm_cwd = normalize_dir cwd in
      let allowed =
        List.exists allow_roots ~f:(fun root ->
          let norm_root = normalize_dir root in
          if String.equal norm_root "/"
          then true
          else
            String.equal norm_cwd norm_root
            || String.is_prefix norm_cwd ~prefix:(norm_root ^ "/"))
      in
      if allowed
      then Ok ()
      else
        Error
          (sprintf
             "Working directory '%s' is outside allowed roots (%s)"
             cwd
             (String.concat ~sep:", " allow_roots)))
  ;;
end

module Ring_buffer = struct
  type 'a entry =
    { seq : int
    ; value : 'a
    }

  type 'a t =
    { max_items : int
    ; mutable next_seq : int
    ; queue : 'a entry Queue.t
    }

  let create ~max_items =
    { max_items = Int.max 1 max_items; next_seq = 1; queue = Queue.create () }
  ;;

  let push t value =
    let seq = t.next_seq in
    t.next_seq <- seq + 1;
    Queue.enqueue t.queue { seq; value };
    while Queue.length t.queue > t.max_items do
      ignore (Queue.dequeue t.queue : 'a entry option)
    done;
    seq
  ;;

  let last_seq t = t.next_seq - 1
  let length t = Queue.length t.queue
  let to_list t = Queue.to_list t.queue

  let since t ~after_seq =
    Queue.to_list t.queue |> List.filter ~f:(fun e -> e.seq > after_seq)
  ;;
end

module Byte_ring = struct
  type chunk =
    { seq : int
    ; data : string
    }

  type t =
    { max_bytes : int
    ; mutable cur_bytes : int
    ; mutable next_seq : int
    ; queue : chunk Queue.t
    }

  let create ~max_bytes =
    { max_bytes = Int.max 256 max_bytes
    ; cur_bytes = 0
    ; next_seq = 1
    ; queue = Queue.create ()
    }
  ;;

  let push t data =
    if String.is_empty data
    then t.next_seq - 1
    else (
      let data =
        if String.length data > t.max_bytes
        then String.suffix data t.max_bytes
        else data
      in
      let seq = t.next_seq in
      t.next_seq <- seq + 1;
      Queue.enqueue t.queue { seq; data };
      t.cur_bytes <- t.cur_bytes + String.length data;
      while t.cur_bytes > t.max_bytes && Queue.length t.queue > 1 do
        match Queue.dequeue t.queue with
        | None -> ()
        | Some dropped -> t.cur_bytes <- t.cur_bytes - String.length dropped.data
      done;
      seq)
  ;;

  let last_seq t = t.next_seq - 1

  let concat_since t ~after_seq =
    let buf = Buffer.create 1024 in
    Queue.iter t.queue ~f:(fun c -> if c.seq > after_seq then Buffer.add_string buf c.data);
    Buffer.contents buf
  ;;

  let concat_all t = concat_since t ~after_seq:0
end
