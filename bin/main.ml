open! Core
open Async
open Ixtty_core
open Ixtty_protocol

let version = "0.1.1"

let print_json_and_exit raw =
  print_endline raw;
  let ok =
    try
      match Yojson.Safe.from_string raw with
      | `Assoc fields ->
        (match List.Assoc.find fields "ok" ~equal:String.equal with
         | Some (`Bool true) -> true
         | _ -> false)
      | _ -> false
    with
    | _ -> false
  in
  Shutdown.exit (if ok then 0 else 1)
;;

let print_env_and_exit env =
  print_endline (Envelope.to_json_string env);
  Shutdown.exit (if Envelope.is_ok env then 0 else 1)
;;

let fail_contract ?next ~code message =
  print_env_and_exit
    (Envelope.failure ?next ~domain:Error_domain.Contract ~code ~message ())
;;

let parse_int_flag flag v =
  match Int.of_string_opt v with
  | Some n -> Ok n
  | None -> Error (sprintf "Flag %s expects an integer, got '%s'" flag v)
;;

let parse_bool_flag flag v =
  match String.lowercase v with
  | "true" | "1" | "yes" -> Ok true
  | "false" | "0" | "no" -> Ok false
  | _ -> Error (sprintf "Flag %s expects true or false, got '%s'" flag v)
;;

let parse_rect s =
  match String.split s ~on:',' |> List.map ~f:Int.of_string_opt with
  | [ Some r1; Some c1; Some r2; Some c2 ] -> Ok { r1; c1; r2; c2 }
  | _ -> Error (sprintf "Invalid --rect '%s' (expected r1,c1,r2,c2)" s)
;;

let parse_env_pair s =
  match String.lsplit2 s ~on:'=' with
  | Some (k, v) when not (String.is_empty k) -> Ok (k, v)
  | _ -> Error (sprintf "Invalid --env '%s' (expected KEY=VALUE)" s)
;;

let split_shell_words s =
  (* Simple whitespace splitter supporting single and double quotes *)
  let len = String.length s in
  let buf = Buffer.create 32 in
  let out = ref [] in
  let in_token = ref false in
  let quote = ref None in
  let i = ref 0 in
  while !i < len do
    let c = s.[!i] in
    match !quote with
    | Some q ->
      if Char.equal c q
      then quote := None
      else if Char.equal q '"' && Char.equal c '\\' && !i + 1 < len
      then (
        incr i;
        Buffer.add_char buf s.[!i])
      else Buffer.add_char buf c;
      incr i
    | None ->
      if Char.is_whitespace c
      then (
        if !in_token
        then (
          out := Buffer.contents buf :: !out;
          Buffer.clear buf;
          in_token := false);
        incr i)
      else if Char.equal c '\'' || Char.equal c '"'
      then (
        quote := Some c;
        in_token := true;
        incr i)
      else (
        Buffer.add_char buf c;
        in_token := true;
        incr i)
  done;
  if !in_token then out := Buffer.contents buf :: !out;
  List.rev !out
;;

let usage_text () =
  {|ixtty - libvterm-backed PTY and TUI inspection CLI for AI agents

Usage:
  ixtty open     [--session NAME] [--rows 24] [--cols 80] [--cwd DIR] [--env K=V] [--wait-ms 250] [--replace] [--unsandboxed] -- <cmd> [args...]
  ixtty screen   [--session NAME] [--format plain|styled|cells] [--scrollback N] [--diff] [--max-lines N] [--row R] [--rect r1,c1,r2,c2]
  ixtty send     [--session NAME] [--enter] [--paste] [--wait-ms 150] "<text>"
  ixtty key      [--session NAME] [--repeat N] [--wait-ms 150] <key> [<key>...]
  ixtty wait     [--session NAME] [--text S] [--regex RE] [--gone S] [--alt-screen true|false] [--idle-ms MS] [--exit] [--timeout-ms 10000]
  ixtty resize   [--session NAME] --rows R --cols C [--wait-ms 150]
  ixtty signal   [--session NAME] <INT|TERM|KILL|HUP|STOP|CONT|WINCH>
  ixtty inspect  [--session NAME] [--row R] [--col C] [--rect r1,c1,r2,c2] [--text S]
  ixtty check    [--session NAME] [--expect-text S]... [--forbid-text S]... [--expect-running true|false] [--expect-alt-screen true|false] [--no-truncated-lines]
  ixtty logs     [--session NAME] [--since-last] [--tail N] [--raw] [--max-bytes 32768]
  ixtty status   [--session NAME]
  ixtty sessions
  ixtty handoff  [--session NAME] [--reason "..."]
  ixtty attach   [--session NAME]
  ixtty close    [--session NAME] [--all]
  ixtty serve    [--sandbox auto|srt|none] [--no-sandbox] [--sandbox-cmd CMD] [--srt-settings PATH] [--allow-cwd DIR]... [--forbid-unsandboxed] [--idle-timeout S] [--foreground] [--status] [--stop]
  ixtty --version
|}
;;

let rpc_call ~session ~auto_start ?(admin = false) ?timeout_s req =
  let slug = Session_slug.sanitize session in
  let%bind resolved =
    if admin
    then Ixtty_daemon.resolve_admin_socket ~slug
    else Ixtty_daemon.resolve_target_socket ~slug ~auto_start_session:auto_start
  in
  match resolved with
  | Error env_fail -> print_env_and_exit env_fail
  | Ok sock_path ->
    (match%bind
       Ixtty_daemon.send_request_to_socket ~sock_path ~session:slug ?timeout_s req
     with
     | Ok raw -> print_json_and_exit raw
     | Error msg ->
       print_env_and_exit
         (Envelope.failure
            ~domain:Error_domain.Environment
            ~code:"DAEMON_RPC_FAILED"
            ~message:msg
            ()))
;;

let cmd_open args =
  let session = ref "default" in
  let rows = ref 24 in
  let cols = ref 80 in
  let cwd = ref None in
  let env = ref [] in
  let wait_ms = ref 250 in
  let replace = ref false in
  let unsandboxed = ref false in
  let rec parse = function
    | [] -> Ok []
    | "--" :: rest -> Ok rest
    | "--session" :: v :: rest ->
      session := v;
      parse rest
    | "--rows" :: v :: rest ->
      Result.bind (parse_int_flag "--rows" v) ~f:(fun n ->
        rows := n;
        parse rest)
    | "--cols" :: v :: rest ->
      Result.bind (parse_int_flag "--cols" v) ~f:(fun n ->
        cols := n;
        parse rest)
    | "--cwd" :: v :: rest ->
      cwd := Some v;
      parse rest
    | "--env" :: v :: rest ->
      Result.bind (parse_env_pair v) ~f:(fun pair ->
        env := pair :: !env;
        parse rest)
    | "--wait-ms" :: v :: rest ->
      Result.bind (parse_int_flag "--wait-ms" v) ~f:(fun n ->
        wait_ms := n;
        parse rest)
    | "--replace" :: rest ->
      replace := true;
      parse rest
    | "--unsandboxed" :: rest ->
      unsandboxed := true;
      parse rest
    | flag :: _ when String.is_prefix flag ~prefix:"--" ->
      Error (sprintf "Unknown flag for open: %s (put command arguments after '--')" flag)
    | rest -> Ok rest
  in
  match parse args with
  | Error msg -> fail_contract ~code:"INVALID_ARGS" msg
  | Ok [] -> fail_contract ~code:"EMPTY_COMMAND" "Usage: ixtty open [options] -- <command> [args...]"
  | Ok argv ->
    let resolved_cwd =
      match !cwd with
      | Some d -> Some d
      | None -> Some (Core_unix.getcwd ())
    in
    rpc_call
      ~session:!session
      ~auto_start:true
      ~admin:!unsandboxed
      (Open
         { argv
         ; rows = !rows
         ; cols = !cols
         ; cwd = resolved_cwd
         ; env = List.rev !env
         ; wait_ms = !wait_ms
         ; replace = !replace
         ; unsandboxed = !unsandboxed
         })
;;

let cmd_screen args =
  let session = ref "default" in
  let format = ref Plain in
  let scrollback = ref 0 in
  let diff = ref false in
  let max_lines = ref None in
  let row = ref None in
  let rect = ref None in
  let rec parse = function
    | [] -> Ok ()
    | "--session" :: v :: rest ->
      session := v;
      parse rest
    | "--format" :: v :: rest ->
      Result.bind (screen_format_of_string v) ~f:(fun f ->
        format := f;
        parse rest)
    | "--scrollback" :: v :: rest ->
      Result.bind (parse_int_flag "--scrollback" v) ~f:(fun n ->
        scrollback := n;
        parse rest)
    | "--diff" :: rest ->
      diff := true;
      parse rest
    | "--max-lines" :: v :: rest ->
      Result.bind (parse_int_flag "--max-lines" v) ~f:(fun n ->
        max_lines := Some n;
        parse rest)
    | "--row" :: v :: rest ->
      Result.bind (parse_int_flag "--row" v) ~f:(fun n ->
        row := Some n;
        parse rest)
    | "--rect" :: v :: rest ->
      Result.bind (parse_rect v) ~f:(fun r ->
        rect := Some r;
        parse rest)
    | other :: _ -> Error (sprintf "Unknown argument for screen: %s" other)
  in
  match parse args with
  | Error msg -> fail_contract ~code:"INVALID_ARGS" msg
  | Ok () ->
    rpc_call
      ~session:!session
      ~auto_start:false
      (Screen
         { format = !format
         ; scrollback = !scrollback
         ; diff = !diff
         ; max_lines = !max_lines
         ; row = !row
         ; rect = !rect
         })
;;

let cmd_send args =
  let session = ref "default" in
  let enter = ref false in
  let paste = ref false in
  let wait_ms = ref 150 in
  let positional = ref [] in
  let rec parse = function
    | [] -> Ok ()
    | "--" :: rest ->
      positional := List.rev_append rest !positional;
      Ok ()
    | "--session" :: v :: rest ->
      session := v;
      parse rest
    | "--enter" :: rest ->
      enter := true;
      parse rest
    | "--paste" :: rest ->
      paste := true;
      parse rest
    | "--wait-ms" :: v :: rest ->
      Result.bind (parse_int_flag "--wait-ms" v) ~f:(fun n ->
        wait_ms := n;
        parse rest)
    | flag :: _ when String.is_prefix flag ~prefix:"--" ->
      Error (sprintf "Unknown flag for send: %s" flag)
    | tok :: rest ->
      positional := tok :: !positional;
      parse rest
  in
  match parse args with
  | Error msg -> fail_contract ~code:"INVALID_ARGS" msg
  | Ok () ->
    let text = String.concat ~sep:" " (List.rev !positional) in
    if String.is_empty text && not !enter
    then fail_contract ~code:"EMPTY_TEXT" "Usage: ixtty send [options] \"<text>\""
    else
      rpc_call
        ~session:!session
        ~auto_start:false
        (Send { text; enter = !enter; paste = !paste; wait_ms = !wait_ms })
;;

let cmd_key args =
  let session = ref "default" in
  let repeat = ref 1 in
  let wait_ms = ref 150 in
  let keys = ref [] in
  let rec parse = function
    | [] -> Ok ()
    | "--session" :: v :: rest ->
      session := v;
      parse rest
    | "--repeat" :: v :: rest ->
      Result.bind (parse_int_flag "--repeat" v) ~f:(fun n ->
        repeat := n;
        parse rest)
    | "--wait-ms" :: v :: rest ->
      Result.bind (parse_int_flag "--wait-ms" v) ~f:(fun n ->
        wait_ms := n;
        parse rest)
    | flag :: _ when String.is_prefix flag ~prefix:"--" ->
      Error (sprintf "Unknown flag for key: %s" flag)
    | k :: rest ->
      keys := k :: !keys;
      parse rest
  in
  match parse args with
  | Error msg -> fail_contract ~code:"INVALID_ARGS" msg
  | Ok () ->
    let ks = List.rev !keys in
    if List.is_empty ks
    then fail_contract ~code:"EMPTY_KEYS" "Usage: ixtty key [options] <key> [<key>...]"
    else
      rpc_call
        ~session:!session
        ~auto_start:false
        (Key { keys = ks; repeat = !repeat; wait_ms = !wait_ms })
;;

let cmd_wait args =
  let session = ref "default" in
  let text = ref None in
  let regex = ref None in
  let gone = ref None in
  let alt_screen = ref None in
  let idle_ms = ref None in
  let wait_exit = ref false in
  let timeout_ms = ref 10000 in
  let rec parse = function
    | [] -> Ok ()
    | "--session" :: v :: rest ->
      session := v;
      parse rest
    | "--text" :: v :: rest ->
      text := Some v;
      parse rest
    | "--regex" :: v :: rest ->
      regex := Some v;
      parse rest
    | "--gone" :: v :: rest ->
      gone := Some v;
      parse rest
    | "--alt-screen" :: v :: rest ->
      Result.bind (parse_bool_flag "--alt-screen" v) ~f:(fun b ->
        alt_screen := Some b;
        parse rest)
    | "--idle-ms" :: v :: rest ->
      Result.bind (parse_int_flag "--idle-ms" v) ~f:(fun n ->
        idle_ms := Some n;
        parse rest)
    | "--exit" :: rest ->
      wait_exit := true;
      parse rest
    | "--timeout-ms" :: v :: rest ->
      Result.bind (parse_int_flag "--timeout-ms" v) ~f:(fun n ->
        timeout_ms := n;
        parse rest)
    | other :: _ -> Error (sprintf "Unknown argument for wait: %s" other)
  in
  match parse args with
  | Error msg -> fail_contract ~code:"INVALID_ARGS" msg
  | Ok () ->
    let rpc_timeout = Float.of_int (!timeout_ms + 5000) /. 1000. in
    rpc_call
      ~session:!session
      ~auto_start:false
      ~timeout_s:rpc_timeout
      (Wait
         { text = !text
         ; regex = !regex
         ; gone = !gone
         ; alt_screen = !alt_screen
         ; idle_ms = !idle_ms
         ; wait_exit = !wait_exit
         ; timeout_ms = !timeout_ms
         })
;;

let cmd_resize args =
  let session = ref "default" in
  let rows = ref None in
  let cols = ref None in
  let wait_ms = ref 150 in
  let rec parse = function
    | [] -> Ok ()
    | "--session" :: v :: rest ->
      session := v;
      parse rest
    | "--rows" :: v :: rest ->
      Result.bind (parse_int_flag "--rows" v) ~f:(fun n ->
        rows := Some n;
        parse rest)
    | "--cols" :: v :: rest ->
      Result.bind (parse_int_flag "--cols" v) ~f:(fun n ->
        cols := Some n;
        parse rest)
    | "--wait-ms" :: v :: rest ->
      Result.bind (parse_int_flag "--wait-ms" v) ~f:(fun n ->
        wait_ms := n;
        parse rest)
    | other :: _ -> Error (sprintf "Unknown argument for resize: %s" other)
  in
  match parse args with
  | Error msg -> fail_contract ~code:"INVALID_ARGS" msg
  | Ok () ->
    (match !rows, !cols with
     | Some r, Some c ->
       rpc_call
         ~session:!session
         ~auto_start:false
         (Resize { rows = r; cols = c; wait_ms = !wait_ms })
     | _ -> fail_contract ~code:"MISSING_DIMENSIONS" "Usage: ixtty resize --rows R --cols C")
;;

let cmd_signal args =
  let session = ref "default" in
  let sig_tok = ref None in
  let rec parse = function
    | [] -> Ok ()
    | "--session" :: v :: rest ->
      session := v;
      parse rest
    | flag :: _ when String.is_prefix flag ~prefix:"--" ->
      Error (sprintf "Unknown flag for signal: %s" flag)
    | tok :: rest ->
      sig_tok := Some tok;
      parse rest
  in
  match parse args with
  | Error msg -> fail_contract ~code:"INVALID_ARGS" msg
  | Ok () ->
    (match !sig_tok with
     | None -> fail_contract ~code:"MISSING_SIGNAL" "Usage: ixtty signal [--session NAME] <INT|TERM|KILL|HUP|STOP|CONT|WINCH>"
     | Some tok ->
       (match signal_of_string tok with
        | Error msg -> fail_contract ~code:"INVALID_SIGNAL" msg
        | Ok signal -> rpc_call ~session:!session ~auto_start:false (Signal { signal })))
;;

let cmd_inspect args =
  let session = ref "default" in
  let row = ref None in
  let col = ref None in
  let rect = ref None in
  let text = ref None in
  let rec parse = function
    | [] -> Ok ()
    | "--session" :: v :: rest ->
      session := v;
      parse rest
    | "--row" :: v :: rest ->
      Result.bind (parse_int_flag "--row" v) ~f:(fun n ->
        row := Some n;
        parse rest)
    | "--col" :: v :: rest ->
      Result.bind (parse_int_flag "--col" v) ~f:(fun n ->
        col := Some n;
        parse rest)
    | "--rect" :: v :: rest ->
      Result.bind (parse_rect v) ~f:(fun r ->
        rect := Some r;
        parse rest)
    | "--text" :: v :: rest ->
      text := Some v;
      parse rest
    | other :: _ -> Error (sprintf "Unknown argument for inspect: %s" other)
  in
  match parse args with
  | Error msg -> fail_contract ~code:"INVALID_ARGS" msg
  | Ok () ->
    rpc_call
      ~session:!session
      ~auto_start:false
      (Inspect { row = !row; col = !col; rect = !rect; text = !text })
;;

let cmd_check args =
  let session = ref "default" in
  let expect_text = ref [] in
  let forbid_text = ref [] in
  let expect_running = ref None in
  let expect_alt_screen = ref None in
  let no_truncated_lines = ref false in
  let rec parse = function
    | [] -> Ok ()
    | "--session" :: v :: rest ->
      session := v;
      parse rest
    | "--expect-text" :: v :: rest ->
      expect_text := v :: !expect_text;
      parse rest
    | "--forbid-text" :: v :: rest ->
      forbid_text := v :: !forbid_text;
      parse rest
    | "--expect-running" :: v :: rest ->
      Result.bind (parse_bool_flag "--expect-running" v) ~f:(fun b ->
        expect_running := Some b;
        parse rest)
    | "--expect-alt-screen" :: v :: rest ->
      Result.bind (parse_bool_flag "--expect-alt-screen" v) ~f:(fun b ->
        expect_alt_screen := Some b;
        parse rest)
    | "--no-truncated-lines" :: rest ->
      no_truncated_lines := true;
      parse rest
    | other :: _ -> Error (sprintf "Unknown argument for check: %s" other)
  in
  match parse args with
  | Error msg -> fail_contract ~code:"INVALID_ARGS" msg
  | Ok () ->
    rpc_call
      ~session:!session
      ~auto_start:false
      (Check
         { expect_text = List.rev !expect_text
         ; forbid_text = List.rev !forbid_text
         ; expect_running = !expect_running
         ; expect_alt_screen = !expect_alt_screen
         ; no_truncated_lines = !no_truncated_lines
         })
;;

let cmd_logs args =
  let session = ref "default" in
  let since_last = ref false in
  let tail = ref None in
  let raw = ref false in
  let max_bytes = ref 32768 in
  let rec parse = function
    | [] -> Ok ()
    | "--session" :: v :: rest ->
      session := v;
      parse rest
    | "--since-last" :: rest ->
      since_last := true;
      parse rest
    | "--tail" :: v :: rest ->
      Result.bind (parse_int_flag "--tail" v) ~f:(fun n ->
        tail := Some n;
        parse rest)
    | "--raw" :: rest ->
      raw := true;
      parse rest
    | "--max-bytes" :: v :: rest ->
      Result.bind (parse_int_flag "--max-bytes" v) ~f:(fun n ->
        max_bytes := n;
        parse rest)
    | other :: _ -> Error (sprintf "Unknown argument for logs: %s" other)
  in
  match parse args with
  | Error msg -> fail_contract ~code:"INVALID_ARGS" msg
  | Ok () ->
    rpc_call
      ~session:!session
      ~auto_start:false
      (Logs
         { since_last = !since_last
         ; tail = !tail
         ; raw = !raw
         ; max_bytes = !max_bytes
         })
;;

let cmd_status args =
  let session = ref "default" in
  let rec parse = function
    | [] -> Ok ()
    | "--session" :: v :: rest ->
      session := v;
      parse rest
    | other :: _ -> Error (sprintf "Unknown argument for status: %s" other)
  in
  match parse args with
  | Error msg -> fail_contract ~code:"INVALID_ARGS" msg
  | Ok () -> rpc_call ~session:!session ~auto_start:false Status
;;

let cmd_sessions args =
  if not (List.is_empty args)
  then fail_contract ~code:"INVALID_ARGS" "sessions takes no arguments"
  else rpc_call ~session:"default" ~auto_start:false Sessions
;;

let cmd_handoff args =
  let session = ref "default" in
  let reason = ref None in
  let rec parse = function
    | [] -> Ok ()
    | "--session" :: v :: rest ->
      session := v;
      parse rest
    | "--reason" :: v :: rest ->
      reason := Some v;
      parse rest
    | other :: _ -> Error (sprintf "Unknown argument for handoff: %s" other)
  in
  match parse args with
  | Error msg -> fail_contract ~code:"INVALID_ARGS" msg
  | Ok () -> rpc_call ~session:!session ~auto_start:false (Handoff { reason = !reason })
;;

let cmd_attach args =
  let session = ref "default" in
  let rec parse = function
    | [] -> Ok ()
    | "--session" :: v :: rest ->
      session := v;
      parse rest
    | other :: _ -> Error (sprintf "Unknown argument for attach: %s" other)
  in
  match parse args with
  | Error msg -> fail_contract ~code:"INVALID_ARGS" msg
  | Ok () ->
    let%bind rc = Ixtty_daemon.attach_client ~slug:(Session_slug.sanitize !session) in
    Shutdown.exit rc
;;

let cmd_close args =
  let session = ref "default" in
  let all = ref false in
  let rec parse = function
    | [] -> Ok ()
    | "--session" :: v :: rest ->
      session := v;
      parse rest
    | "--all" :: rest ->
      all := true;
      parse rest
    | other :: _ -> Error (sprintf "Unknown argument for close: %s" other)
  in
  match parse args with
  | Error msg -> fail_contract ~code:"INVALID_ARGS" msg
  | Ok () -> rpc_call ~session:!session ~auto_start:false (Close { all = !all })
;;

let parse_serve_config args =
  let sandbox_mode = ref Sandbox_policy.Auto in
  let srt_settings = ref None in
  let allow_cwds = ref [] in
  let allow_unsandboxed_admin = ref true in
  let idle_timeout_s = ref 0 in
  let foreground = ref false in
  let status_only = ref false in
  let stop_only = ref false in
  let rec parse = function
    | [] -> Ok ()
    | "--sandbox" :: v :: rest ->
      Result.bind (Sandbox_policy.parse_mode v) ~f:(fun m ->
        sandbox_mode := m;
        parse rest)
    | "--no-sandbox" :: rest ->
      sandbox_mode := Sandbox_policy.None_mode;
      parse rest
    | "--sandbox-cmd" :: v :: rest ->
      sandbox_mode := Sandbox_policy.Custom (split_shell_words v);
      parse rest
    | "--srt-settings" :: v :: rest ->
      srt_settings := Some v;
      parse rest
    | "--allow-cwd" :: v :: rest ->
      allow_cwds := v :: !allow_cwds;
      parse rest
    | "--forbid-unsandboxed" :: rest ->
      allow_unsandboxed_admin := false;
      parse rest
    | "--idle-timeout" :: v :: rest ->
      Result.bind (parse_int_flag "--idle-timeout" v) ~f:(fun n ->
        idle_timeout_s := Int.max 0 n;
        parse rest)
    | "--foreground" :: rest ->
      foreground := true;
      parse rest
    | "--status" :: rest ->
      status_only := true;
      parse rest
    | "--stop" :: rest ->
      stop_only := true;
      parse rest
    | other :: _ -> Error (sprintf "Unknown argument for serve: %s" other)
  in
  match parse args with
  | Error e -> Error e
  | Ok () ->
    let srt_path = Ixtty_daemon.find_executable_on_path "srt" in
    let open Result.Let_syntax in
    let%bind resolved_sandbox =
      Sandbox_policy.resolve ~mode:!sandbox_mode ~srt_path ~srt_settings:!srt_settings
    in
    let%bind resolved_cwds =
      List.rev !allow_cwds |> List.map ~f:Ixtty_daemon.canonicalize_dir |> Result.all
    in
    Ok
      ( resolved_sandbox
      , resolved_cwds
      , !allow_unsandboxed_admin
      , !idle_timeout_s
      , !foreground
      , !status_only
      , !stop_only )
;;

let cmd_serve args =
  match parse_serve_config args with
  | Error msg -> fail_contract ~code:"INVALID_SERVE_CONFIG" msg
  | Ok
      ( sandbox
      , allow_cwds
      , allow_unsandboxed_admin
      , idle_timeout_s
      , foreground
      , status_only
      , stop_only ) ->
    let sock_path = Ixtty_daemon.Paths.host_socket_path () in
    let admin_sock_path = Ixtty_daemon.Paths.admin_socket_path () in
    let lock_path = Ixtty_daemon.Paths.host_lock_path () in
    if status_only
    then (
      if%bind Ixtty_daemon.socket_reachable sock_path
      then (
        match%bind Ixtty_daemon.send_request_to_socket ~sock_path Host_status with
        | Ok raw -> print_json_and_exit raw
        | Error msg ->
          print_env_and_exit
            (Envelope.failure
               ~domain:Error_domain.Environment
               ~code:"HOST_STATUS_FAILED"
               ~message:msg
               ()))
      else
        print_env_and_exit
          (Envelope.success
             (`Assoc
               [ "running", `Bool false
               ; "socket", `String sock_path
               ])))
    else if stop_only
    then (
      if%bind Ixtty_daemon.socket_reachable sock_path
      then (
        let%bind rpc_res = Ixtty_daemon.send_request_to_socket ~sock_path Host_shutdown in
        ignore (Ixtty_daemon.wait_lock_free ~lock_path ~timeout_ms:5000 : bool Deferred.t);
        let%bind _freed = Ixtty_daemon.wait_lock_free ~lock_path ~timeout_ms:5000 in
        match rpc_res with
        | Ok raw -> print_json_and_exit raw
        | Error msg ->
          print_env_and_exit
            (Envelope.failure
               ~domain:Error_domain.Environment
               ~code:"HOST_STOP_FAILED"
               ~message:msg
               ()))
      else
        print_env_and_exit
          (Envelope.success
             (`Assoc [ "shutdown", `Bool false; "reason", `String "not_running" ])))
    else if foreground
    then (
      let config : Ixtty_daemon.daemon_config =
        { is_host = true
        ; sandbox
        ; allow_cwds
        ; allow_unsandboxed_admin
        ; idle_timeout_s
        ; socket_path = sock_path
        ; admin_socket_path = Some admin_sock_path
        ; lock_path
        }
      in
      match%bind Ixtty_daemon.run_server config with
      | Ok () -> Shutdown.exit 0
      | Error msg ->
        print_env_and_exit
          (Envelope.failure
             ~domain:Error_domain.Environment
             ~code:"SERVE_FAILED"
             ~message:msg
             ()))
    else (
      if%bind Ixtty_daemon.socket_reachable sock_path
      then (
        match%bind Ixtty_daemon.send_request_to_socket ~sock_path Host_status with
        | Ok raw -> print_json_and_exit raw
        | Error msg ->
          print_env_and_exit
            (Envelope.failure
               ~domain:Error_domain.Environment
               ~code:"HOST_DAEMON_UNREACHABLE"
               ~message:msg
               ()))
      else (
        let self_exe = Stdlib.Sys.executable_name in
        let child_args =
          [ self_exe; "serve"; "--foreground" ] @ args
        in
        ignore (Ixtty_pty.spawn_detached ~argv:child_args : int);
        if%bind Ixtty_daemon.wait_for_socket ~sock_path ~timeout_ms:5000
        then (
          match%bind Ixtty_daemon.send_request_to_socket ~sock_path Host_status with
          | Ok raw -> print_json_and_exit raw
          | Error msg ->
            print_env_and_exit
              (Envelope.failure
                 ~domain:Error_domain.Environment
                 ~code:"SERVE_START_FAILED"
                 ~message:msg
                 ()))
        else
          print_env_and_exit
            (Envelope.failure
               ~domain:Error_domain.Environment
               ~code:"SERVE_START_TIMEOUT"
               ~message:(sprintf "Timed out waiting for host daemon at %s" sock_path)
               ())))
;;

let cmd_session_daemon args =
  let session = ref "default" in
  let rec parse = function
    | [] -> ()
    | "--session" :: v :: rest ->
      session := v;
      parse rest
    | _ :: rest -> parse rest
  in
  parse args;
  let slug = Session_slug.sanitize !session in
  let sock_path = Ixtty_daemon.Paths.session_socket_path ~slug in
  let lock_path = Ixtty_daemon.Paths.session_lock_path ~slug in
  (* Local per-session daemon respects IXTTY_SANDBOX env if set, otherwise none *)
  let mode =
    match Sys.getenv "IXTTY_SANDBOX" with
    | Some s when not (String.is_empty s) ->
      (match Sandbox_policy.parse_mode s with
       | Ok m -> m
       | Error _ -> Sandbox_policy.None_mode)
    | _ -> Sandbox_policy.None_mode
  in
  let srt_path = Ixtty_daemon.find_executable_on_path "srt" in
  let sandbox =
    match Sandbox_policy.resolve ~mode ~srt_path ~srt_settings:None with
    | Ok r -> r
    | Error _ -> { Sandbox_policy.mode_name = "none"; strategy = Direct }
  in
  let config : Ixtty_daemon.daemon_config =
    { is_host = false
    ; sandbox
    ; allow_cwds = []
    ; allow_unsandboxed_admin = false
    ; idle_timeout_s = 600
    ; socket_path = sock_path
    ; admin_socket_path = None
    ; lock_path
    }
  in
  match%bind Ixtty_daemon.run_server config with
  | Ok () -> Shutdown.exit 0
  | Error _ -> Shutdown.exit 1
;;

let dispatch argv =
  match argv with
  | [] | [ "-h" ] | [ "--help" ] | [ "help" ] ->
    print_string (usage_text ());
    Shutdown.exit 0
  | [ "-v" ] | [ "--version" ] | [ "version" ] ->
    print_env_and_exit
      (Envelope.success
         (`Assoc
           [ "name", `String "ixtty"
           ; "version", `String version
           ; "vt_backend", `String "libvterm"
           ]))
  | "open" :: rest -> cmd_open rest
  | "screen" :: rest -> cmd_screen rest
  | "send" :: rest -> cmd_send rest
  | "key" :: rest -> cmd_key rest
  | "wait" :: rest -> cmd_wait rest
  | "resize" :: rest -> cmd_resize rest
  | "signal" :: rest -> cmd_signal rest
  | "inspect" :: rest -> cmd_inspect rest
  | "check" :: rest -> cmd_check rest
  | "logs" :: rest -> cmd_logs rest
  | "status" :: rest -> cmd_status rest
  | "sessions" :: rest -> cmd_sessions rest
  | "handoff" :: rest -> cmd_handoff rest
  | "attach" :: rest -> cmd_attach rest
  | "close" :: rest -> cmd_close rest
  | "serve" :: rest -> cmd_serve rest
  | "_session-daemon" :: rest -> cmd_session_daemon rest
  | unknown :: _ ->
    fail_contract
      ~code:"UNKNOWN_COMMAND"
      ~next:"Run `ixtty --help` to see available commands."
      (sprintf "Unknown command: %s" unknown)
;;

let () =
  let argv = Array.to_list (Sys.get_argv ()) |> List.tl |> Option.value ~default:[] in
  don't_wait_for (dispatch argv);
  never_returns (Scheduler.go ())
;;
