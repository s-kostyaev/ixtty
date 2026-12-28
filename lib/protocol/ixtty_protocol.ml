open! Core

let protocol_version = "ixtty.v1"

type screen_format =
  | Plain
  | Styled
  | Cells
[@@deriving sexp, compare, equal]

let screen_format_to_string = function
  | Plain -> "plain"
  | Styled -> "styled"
  | Cells -> "cells"
;;

let screen_format_of_string = function
  | "plain" -> Ok Plain
  | "styled" -> Ok Styled
  | "cells" -> Ok Cells
  | other -> Error (sprintf "Unknown format '%s' (expected plain, styled, or cells)" other)
;;

type rect =
  { r1 : int
  ; c1 : int
  ; r2 : int
  ; c2 : int
  }
[@@deriving sexp, compare, equal]

type signal_name =
  [ `INT
  | `TERM
  | `KILL
  | `HUP
  | `STOP
  | `CONT
  | `WINCH
  ]
[@@deriving sexp, compare, equal]

let signal_to_string = function
  | `INT -> "INT"
  | `TERM -> "TERM"
  | `KILL -> "KILL"
  | `HUP -> "HUP"
  | `STOP -> "STOP"
  | `CONT -> "CONT"
  | `WINCH -> "WINCH"
;;

let signal_of_string s =
  match String.uppercase (String.strip s) with
  | "INT" | "SIGINT" -> Ok `INT
  | "TERM" | "SIGTERM" -> Ok `TERM
  | "KILL" | "SIGKILL" -> Ok `KILL
  | "HUP" | "SIGHUP" -> Ok `HUP
  | "STOP" | "SIGSTOP" -> Ok `STOP
  | "CONT" | "SIGCONT" -> Ok `CONT
  | "WINCH" | "SIGWINCH" -> Ok `WINCH
  | other -> Error (sprintf "Unknown signal '%s' (expected INT, TERM, KILL, HUP, STOP, CONT, WINCH)" other)
;;

(* IMPORTANT SECURITY INVARIANT:
   `unsandboxed = true` on `Open` is ALWAYS rejected on the agent-accessible
   `sessions/host.sock`. It is accepted ONLY on the host-only `admin/control.sock`
   (which is excluded from srt's allowUnixSockets) unless `--forbid-unsandboxed`
   is set on `ixtty serve`. *)
type request =
  | Open of
      { argv : string list
      ; rows : int
      ; cols : int
      ; cwd : string option
      ; env : (string * string) list
      ; wait_ms : int
      ; replace : bool
      ; unsandboxed : bool
      }
  | Screen of
      { format : screen_format
      ; scrollback : int
      ; diff : bool
      ; max_lines : int option
      ; row : int option
      ; rect : rect option
      }
  | Send of
      { text : string
      ; enter : bool
      ; paste : bool
      ; wait_ms : int
      }
  | Key of
      { keys : string list
      ; repeat : int
      ; wait_ms : int
      }
  | Wait of
      { text : string option
      ; regex : string option
      ; gone : string option
      ; alt_screen : bool option
      ; idle_ms : int option
      ; wait_exit : bool
      ; timeout_ms : int
      }
  | Resize of
      { rows : int
      ; cols : int
      ; wait_ms : int
      }
  | Signal of { signal : signal_name }
  | Inspect of
      { row : int option
      ; col : int option
      ; rect : rect option
      ; text : string option
      }
  | Check of
      { expect_text : string list
      ; forbid_text : string list
      ; expect_running : bool option
      ; expect_alt_screen : bool option
      ; no_truncated_lines : bool
      }
  | Logs of
      { since_last : bool
      ; tail : int option
      ; raw : bool
      ; max_bytes : int
      }
  | Status
  | Sessions
  | Handoff of { reason : string option }
  | Close of { all : bool }
  | Host_status
  | Host_shutdown
[@@deriving sexp]

let opt_field k f = function
  | None -> []
  | Some v -> [ k, f v ]
;;

let rect_to_yojson r =
  `Assoc [ "r1", `Int r.r1; "c1", `Int r.c1; "r2", `Int r.r2; "c2", `Int r.c2 ]
;;

let rect_of_yojson = function
  | `Assoc fields ->
    let get k =
      match List.Assoc.find fields k ~equal:String.equal with
      | Some (`Int n) -> Ok n
      | _ -> Error (sprintf "Missing integer field '%s' in rect" k)
    in
    (match get "r1", get "c1", get "r2", get "c2" with
     | Ok r1, Ok c1, Ok r2, Ok c2 -> Ok { r1; c1; r2; c2 }
     | Error e, _, _, _ | _, Error e, _, _ | _, _, Error e, _ | _, _, _, Error e -> Error e)
  | _ -> Error "rect must be a JSON object"
;;

let request_to_yojson ?session req =
  let base =
    [ "version", `String protocol_version ]
    @ opt_field "session" (fun s -> `String s) session
  in
  let payload =
    match req with
    | Open { argv; rows; cols; cwd; env; wait_ms; replace; unsandboxed } ->
      [ "op", `String "open"
      ; "argv", `List (List.map argv ~f:(fun s -> `String s))
      ; "rows", `Int rows
      ; "cols", `Int cols
      ; "env", `List (List.map env ~f:(fun (k, v) -> `List [ `String k; `String v ]))
      ; "wait_ms", `Int wait_ms
      ; "replace", `Bool replace
      ; "unsandboxed", `Bool unsandboxed
      ]
      @ opt_field "cwd" (fun s -> `String s) cwd
    | Screen { format; scrollback; diff; max_lines; row; rect } ->
      [ "op", `String "screen"
      ; "format", `String (screen_format_to_string format)
      ; "scrollback", `Int scrollback
      ; "diff", `Bool diff
      ]
      @ opt_field "max_lines" (fun n -> `Int n) max_lines
      @ opt_field "row" (fun n -> `Int n) row
      @ opt_field "rect" rect_to_yojson rect
    | Send { text; enter; paste; wait_ms } ->
      [ "op", `String "send"
      ; "text", `String text
      ; "enter", `Bool enter
      ; "paste", `Bool paste
      ; "wait_ms", `Int wait_ms
      ]
    | Key { keys; repeat; wait_ms } ->
      [ "op", `String "key"
      ; "keys", `List (List.map keys ~f:(fun s -> `String s))
      ; "repeat", `Int repeat
      ; "wait_ms", `Int wait_ms
      ]
    | Wait { text; regex; gone; alt_screen; idle_ms; wait_exit; timeout_ms } ->
      [ "op", `String "wait"
      ; "wait_exit", `Bool wait_exit
      ; "timeout_ms", `Int timeout_ms
      ]
      @ opt_field "text" (fun s -> `String s) text
      @ opt_field "regex" (fun s -> `String s) regex
      @ opt_field "gone" (fun s -> `String s) gone
      @ opt_field "alt_screen" (fun b -> `Bool b) alt_screen
      @ opt_field "idle_ms" (fun n -> `Int n) idle_ms
    | Resize { rows; cols; wait_ms } ->
      [ "op", `String "resize"
      ; "rows", `Int rows
      ; "cols", `Int cols
      ; "wait_ms", `Int wait_ms
      ]
    | Signal { signal } ->
      [ "op", `String "signal"; "signal", `String (signal_to_string signal) ]
    | Inspect { row; col; rect; text } ->
      [ "op", `String "inspect" ]
      @ opt_field "row" (fun n -> `Int n) row
      @ opt_field "col" (fun n -> `Int n) col
      @ opt_field "rect" rect_to_yojson rect
      @ opt_field "text" (fun s -> `String s) text
    | Check { expect_text; forbid_text; expect_running; expect_alt_screen; no_truncated_lines } ->
      [ "op", `String "check"
      ; "expect_text", `List (List.map expect_text ~f:(fun s -> `String s))
      ; "forbid_text", `List (List.map forbid_text ~f:(fun s -> `String s))
      ; "no_truncated_lines", `Bool no_truncated_lines
      ]
      @ opt_field "expect_running" (fun b -> `Bool b) expect_running
      @ opt_field "expect_alt_screen" (fun b -> `Bool b) expect_alt_screen
    | Logs { since_last; tail; raw; max_bytes } ->
      [ "op", `String "logs"
      ; "since_last", `Bool since_last
      ; "raw", `Bool raw
      ; "max_bytes", `Int max_bytes
      ]
      @ opt_field "tail" (fun n -> `Int n) tail
    | Status -> [ "op", `String "status" ]
    | Sessions -> [ "op", `String "sessions" ]
    | Handoff { reason } ->
      [ "op", `String "handoff" ] @ opt_field "reason" (fun s -> `String s) reason
    | Close { all } -> [ "op", `String "close"; "all", `Bool all ]
    | Host_status -> [ "op", `String "host_status" ]
    | Host_shutdown -> [ "op", `String "host_shutdown" ]
  in
  `Assoc (base @ payload)
;;

let find_field fields k = List.Assoc.find fields k ~equal:String.equal

let get_string fields k =
  match find_field fields k with
  | Some (`String s) -> Ok s
  | _ -> Error (sprintf "Missing string field '%s'" k)
;;

let get_string_opt fields k =
  match find_field fields k with
  | None | Some `Null -> Ok None
  | Some (`String s) -> Ok (Some s)
  | _ -> Error (sprintf "Field '%s' must be a string" k)
;;

let get_int fields ~default k =
  match find_field fields k with
  | None | Some `Null -> Ok default
  | Some (`Int n) -> Ok n
  | _ -> Error (sprintf "Field '%s' must be an integer" k)
;;

let get_int_opt fields k =
  match find_field fields k with
  | None | Some `Null -> Ok None
  | Some (`Int n) -> Ok (Some n)
  | _ -> Error (sprintf "Field '%s' must be an integer" k)
;;

let get_bool fields ~default k =
  match find_field fields k with
  | None | Some `Null -> Ok default
  | Some (`Bool b) -> Ok b
  | _ -> Error (sprintf "Field '%s' must be a boolean" k)
;;

let get_bool_opt fields k =
  match find_field fields k with
  | None | Some `Null -> Ok None
  | Some (`Bool b) -> Ok (Some b)
  | _ -> Error (sprintf "Field '%s' must be a boolean" k)
;;

let get_string_list fields ~default k =
  match find_field fields k with
  | None | Some `Null -> Ok default
  | Some (`List items) ->
    List.fold_result items ~init:[] ~f:(fun acc item ->
      match item with
      | `String s -> Ok (s :: acc)
      | _ -> Error (sprintf "Field '%s' must be a list of strings" k))
    |> Result.map ~f:List.rev
  | _ -> Error (sprintf "Field '%s' must be a list of strings" k)
;;

let get_env_list fields k =
  match find_field fields k with
  | None | Some `Null -> Ok []
  | Some (`List items) ->
    List.fold_result items ~init:[] ~f:(fun acc item ->
      match item with
      | `List [ `String ek; `String ev ] -> Ok ((ek, ev) :: acc)
      | _ -> Error (sprintf "Field '%s' must be a list of [key, value] pairs" k))
    |> Result.map ~f:List.rev
  | _ -> Error (sprintf "Field '%s' must be a list of [key, value] pairs" k)
;;

let request_of_yojson json =
  let open Result.Let_syntax in
  match json with
  | `Assoc fields ->
    let%bind session = get_string_opt fields "session" in
    let%bind op = get_string fields "op" in
    let%bind req =
      match op with
      | "open" ->
        let%bind argv = get_string_list fields ~default:[] "argv" in
        let%bind rows = get_int fields ~default:24 "rows" in
        let%bind cols = get_int fields ~default:80 "cols" in
        let%bind cwd = get_string_opt fields "cwd" in
        let%bind env = get_env_list fields "env" in
        let%bind wait_ms = get_int fields ~default:250 "wait_ms" in
        let%bind replace = get_bool fields ~default:false "replace" in
        let%bind unsandboxed = get_bool fields ~default:false "unsandboxed" in
        Ok (Open { argv; rows; cols; cwd; env; wait_ms; replace; unsandboxed })
      | "screen" ->
        let%bind fmt_s =
          match find_field fields "format" with
          | None | Some `Null -> Ok "plain"
          | Some (`String s) -> Ok s
          | _ -> Error "Field 'format' must be a string"
        in
        let%bind format = screen_format_of_string fmt_s in
        let%bind scrollback = get_int fields ~default:0 "scrollback" in
        let%bind diff = get_bool fields ~default:false "diff" in
        let%bind max_lines = get_int_opt fields "max_lines" in
        let%bind row = get_int_opt fields "row" in
        let%bind rect =
          match find_field fields "rect" with
          | None | Some `Null -> Ok None
          | Some j -> Result.map (rect_of_yojson j) ~f:Option.some
        in
        Ok (Screen { format; scrollback; diff; max_lines; row; rect })
      | "send" ->
        let%bind text = get_string fields "text" in
        let%bind enter = get_bool fields ~default:false "enter" in
        let%bind paste = get_bool fields ~default:false "paste" in
        let%bind wait_ms = get_int fields ~default:150 "wait_ms" in
        Ok (Send { text; enter; paste; wait_ms })
      | "key" ->
        let%bind keys = get_string_list fields ~default:[] "keys" in
        let%bind repeat = get_int fields ~default:1 "repeat" in
        let%bind wait_ms = get_int fields ~default:150 "wait_ms" in
        Ok (Key { keys; repeat; wait_ms })
      | "wait" ->
        let%bind text = get_string_opt fields "text" in
        let%bind regex = get_string_opt fields "regex" in
        let%bind gone = get_string_opt fields "gone" in
        let%bind alt_screen = get_bool_opt fields "alt_screen" in
        let%bind idle_ms = get_int_opt fields "idle_ms" in
        let%bind wait_exit = get_bool fields ~default:false "wait_exit" in
        let%bind timeout_ms = get_int fields ~default:10000 "timeout_ms" in
        Ok (Wait { text; regex; gone; alt_screen; idle_ms; wait_exit; timeout_ms })
      | "resize" ->
        let%bind rows = get_int fields ~default:24 "rows" in
        let%bind cols = get_int fields ~default:80 "cols" in
        let%bind wait_ms = get_int fields ~default:150 "wait_ms" in
        Ok (Resize { rows; cols; wait_ms })
      | "signal" ->
        let%bind sig_s = get_string fields "signal" in
        let%bind signal = signal_of_string sig_s in
        Ok (Signal { signal })
      | "inspect" ->
        let%bind row = get_int_opt fields "row" in
        let%bind col = get_int_opt fields "col" in
        let%bind rect =
          match find_field fields "rect" with
          | None | Some `Null -> Ok None
          | Some j -> Result.map (rect_of_yojson j) ~f:Option.some
        in
        let%bind text = get_string_opt fields "text" in
        Ok (Inspect { row; col; rect; text })
      | "check" ->
        let%bind expect_text = get_string_list fields ~default:[] "expect_text" in
        let%bind forbid_text = get_string_list fields ~default:[] "forbid_text" in
        let%bind expect_running = get_bool_opt fields "expect_running" in
        let%bind expect_alt_screen = get_bool_opt fields "expect_alt_screen" in
        let%bind no_truncated_lines = get_bool fields ~default:false "no_truncated_lines" in
        Ok (Check { expect_text; forbid_text; expect_running; expect_alt_screen; no_truncated_lines })
      | "logs" ->
        let%bind since_last = get_bool fields ~default:false "since_last" in
        let%bind tail = get_int_opt fields "tail" in
        let%bind raw = get_bool fields ~default:false "raw" in
        let%bind max_bytes = get_int fields ~default:32768 "max_bytes" in
        Ok (Logs { since_last; tail; raw; max_bytes })
      | "status" -> Ok Status
      | "sessions" -> Ok Sessions
      | "handoff" ->
        let%bind reason = get_string_opt fields "reason" in
        Ok (Handoff { reason })
      | "close" ->
        let%bind all = get_bool fields ~default:false "all" in
        Ok (Close { all })
      | "host_status" -> Ok Host_status
      | "host_shutdown" -> Ok Host_shutdown
      | other -> Error (sprintf "Unknown op '%s'" other)
    in
    Ok (session, req)
  | _ -> Error "Request must be a JSON object"
;;
