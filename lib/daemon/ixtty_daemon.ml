open! Core
open Async
open Ixtty_core
open Ixtty_protocol

module Paths = struct
  let is_macos () =
    try
      let ic = Core_unix.open_process_in "uname -s" in
      let line = In_channel.input_line ic in
      ignore (Core_unix.close_process_in ic : Core_unix.Exit_or_signal.t);
      match line with
      | Some s -> String.equal (String.strip s) "Darwin"
      | None -> false
    with
    | _ -> false
  ;;

  let home_dir () =
    match Sys.getenv "HOME" with
    | Some h when not (String.is_empty h) -> h
    | _ -> "/tmp"
  ;;

  let state_root () =
    match Sys.getenv "IXTTY_STATE_DIR" with
    | Some d when not (String.is_empty d) -> d
    | _ ->
      if is_macos ()
      then
        Filename.concat
          (Filename.concat (Filename.concat (home_dir ()) "Library") "Application Support")
          "ixtty"
      else (
        match Sys.getenv "XDG_STATE_HOME" with
        | Some x when not (String.is_empty x) -> Filename.concat x "ixtty"
        | _ -> Filename.concat (Filename.concat (home_dir ()) ".local/state") "ixtty")
  ;;

  let sessions_root () = Filename.concat (state_root ()) "sessions"
  let admin_root () = Filename.concat (state_root ()) "admin"

  let short_sock_path ~tag ~dir ~filename =
    let candidate = Filename.concat dir filename in
    if String.length candidate < 96
    then candidate
    else (
      let digest = Md5.to_hex (Md5.digest_string (dir ^ "/" ^ filename)) in
      let uid = Core_unix.getuid () in
      sprintf "/tmp/ixt-%d-%s-%s.sock" uid tag (String.prefix digest 12))
  ;;

  let host_socket_path () =
    short_sock_path ~tag:"host" ~dir:(sessions_root ()) ~filename:"host.sock"
  ;;

  let admin_socket_path () =
    short_sock_path ~tag:"adm" ~dir:(admin_root ()) ~filename:"control.sock"
  ;;

  let admin_srt_settings_path () = Filename.concat (admin_root ()) "srt-settings.json"

  let host_lock_path () = Filename.concat (sessions_root ()) "host.lock"

  let session_dir ~slug = Filename.concat (sessions_root ()) (Session_slug.sanitize slug)

  let session_socket_path ~slug =
    let dir = session_dir ~slug in
    short_sock_path ~tag:"s" ~dir ~filename:"daemon.sock"
  ;;

  let session_lock_path ~slug = Filename.concat (session_dir ~slug) "daemon.lock"

  let ensure_dir dir = Core_unix.mkdir_p ~perm:0o700 dir
end

let write_private_file ~path ~contents =
  let tmp = sprintf "%s.tmp.%d" path (Pid.to_int (Core_unix.getpid ())) in
  let fd =
    Core_unix.openfile
      tmp
      ~mode:
        [ Core_unix.O_WRONLY
        ; Core_unix.O_CREAT
        ; Core_unix.O_TRUNC
        ; Core_unix.O_CLOEXEC
        ]
      ~perm:0o600
  in
  Exn.protect
    ~f:(fun () ->
      let len = String.length contents in
      let rec loop pos =
        if pos < len
        then (
          let n = Core_unix.single_write_substring fd ~buf:contents ~pos ~len:(len - pos) in
          if n > 0 then loop (pos + n))
      in
      loop 0)
    ~finally:(fun () -> try Core_unix.close fd with _ -> ());
  Core_unix.rename ~src:tmp ~dst:path
;;

let prepare_srt_pty_sandbox (sandbox : Sandbox_policy.resolved) =
  match sandbox.strategy with
  | Sandbox_policy.Direct | Sandbox_policy.Prefix _ -> sandbox
  | Sandbox_policy.Srt_c { bin; settings } ->
    let source_path =
      match settings with
      | Some p -> Some p
      | None ->
        let def = Filename.concat (Paths.home_dir ()) ".srt-settings.json" in
        if Stdlib.Sys.file_exists def then Some def else None
    in
    let raw =
      match source_path with
      | Some p -> (try In_channel.read_all p with _ -> "{}")
      | None -> "{}"
    in
    (match Sandbox_policy.ensure_allow_pty_json raw with
     | Error _ -> sandbox
     | Ok merged ->
       (try
          Paths.ensure_dir (Paths.admin_root ());
          let dst = Paths.admin_srt_settings_path () in
          write_private_file ~path:dst ~contents:merged;
          { Sandbox_policy.mode_name = "srt"
          ; strategy = Srt_c { bin; settings = Some dst }
          }
        with
        | _ -> sandbox))
;;

let find_executable_on_path name =
  if String.contains name '/'
  then
    if Stdlib.Sys.file_exists name
    then Some name
    else None
  else (
    match Sys.getenv "PATH" with
    | None -> None
    | Some path ->
      String.split path ~on:':'
      |> List.find_map ~f:(fun dir ->
        if String.is_empty dir
        then None
        else (
          let candidate = Filename.concat dir name in
          try
            let st = Core_unix.stat candidate in
            if Poly.equal st.st_kind Core_unix.S_REG && st.st_perm land 0o111 <> 0
            then Some candidate
            else None
          with
          | _ -> None)))
;;

let canonicalize_dir dir =
  try Ok (Filename_unix.realpath dir) with
  | exn -> Error (sprintf "Directory '%s' cannot be resolved: %s" dir (Exn.to_string exn))
;;

type daemon_config =
  { is_host : bool
  ; sandbox : Sandbox_policy.resolved
  ; allow_cwds : string list
  ; allow_unsandboxed_admin : bool
  ; idle_timeout_s : int
  ; socket_path : string
  ; admin_socket_path : string option
  ; lock_path : string
  }

module Session = struct
  type t =
    { slug : string
    ; pty : Ixtty_pty.t
    ; async_fd : Fd.t
    ; vt : Ixtty_vt.Default.t
    ; argv : string list
    ; cwd : string option
    ; sandbox : Sandbox_policy.resolved
    ; raw_ring : Byte_ring.t
    ; started_at : Time_float.t
    ; mutable running : bool
    ; mutable exit_status : Ixtty_pty.exit_status option
    ; mutable last_output_at : Time_float.t
    ; mutable last_activity_at : Time_float.t
    ; mutable seq : int
    ; mutable last_screen_lines : string list
    ; mutable last_bell_count : int
    ; mutable last_raw_seq : int
    ; mutable last_sb_total : int
    ; mutable attach_writers : (int * (string -> unit)) list
    ; mutable next_attach_id : int
    ; mutable waiters : unit Ivar.t list
    ; exited_ivar : unit Ivar.t
    ; closed_ivar : unit Ivar.t
    }

  let notify_waiters t =
    let ws = t.waiters in
    t.waiters <- [];
    List.iter ws ~f:(fun iv -> Ivar.fill_if_empty iv ())
  ;;

  let next_event t =
    let iv = Ivar.create () in
    t.waiters <- iv :: t.waiters;
    Ivar.read iv
  ;;

  let exit_code_of_status = function
    | None -> None
    | Some (Ixtty_pty.Exited code) -> Some code
    | Some (Ixtty_pty.Signaled sig_num) -> Some (128 + sig_num)
  ;;

  let reap_if_exited t =
    if t.running
    then (
      match Ixtty_pty.waitpid_nohang t.pty with
      | None -> ()
      | Some status ->
        t.running <- false;
        t.exit_status <- Some status;
        t.seq <- t.seq + 1;
        Ivar.fill_if_empty t.exited_ivar ();
        notify_waiters t)
  ;;

  let feed_chunk t chunk =
    if not (String.is_empty chunk)
    then (
      let reply = Ixtty_vt.Default.feed t.vt chunk in
      if not (String.is_empty reply)
      then ignore (Ixtty_pty.write_all t.pty reply : (unit, string) Result.t);
      ignore (Byte_ring.push t.raw_ring chunk : int);
      let now = Time_float.now () in
      t.last_output_at <- now;
      t.last_activity_at <- now;
      t.seq <- t.seq + 1;
      List.iter t.attach_writers ~f:(fun (_id, f) ->
        try f chunk with _ -> ());
      notify_waiters t)
  ;;

  let drain_available t =
    let fd = Ixtty_pty.master_fd t.pty in
    let buf = Bytes.create 16384 in
    let rec loop () =
      match Core_unix.read fd ~buf ~pos:0 ~len:(Bytes.length buf) with
      | 0 -> `Eof
      | n ->
        feed_chunk t (Bytes.To_string.sub buf ~pos:0 ~len:n);
        loop ()
      | exception Core_unix.Unix_error ((EAGAIN | EWOULDBLOCK | EINTR), _, _) -> `Again
      | exception Core_unix.Unix_error (EIO, _, _) -> `Eof
      | exception _ -> `Eof
    in
    loop ()
  ;;

  let start_reader_loop t =
    let rec loop () =
      if Ivar.is_full t.closed_ivar
      then return ()
      else (
        let ready = Fd.ready_to t.async_fd `Read in
        let closed = Ivar.read t.closed_ivar in
        match%bind
          Deferred.choose
            [ Deferred.choice ready (fun r -> `Ready r)
            ; Deferred.choice closed (fun () -> `Closed)
            ]
        with
        | `Closed -> return ()
        | `Ready (`Bad_fd | `Closed) ->
          reap_if_exited t;
          return ()
        | `Ready `Ready ->
          (match drain_available t with
           | `Again -> loop ()
           | `Eof ->
             let rec reap_loop attempts =
               reap_if_exited t;
               if (not t.running) || attempts >= 20
               then (
                 if t.running
                 then (
                   t.running <- false;
                   t.seq <- t.seq + 1;
                   Ivar.fill_if_empty t.exited_ivar ();
                   notify_waiters t);
                 return ())
               else (
                 let%bind () = Clock.after (Time_float.Span.of_ms 10.) in
                 reap_loop (attempts + 1))
             in
             reap_loop 0))
    in
    don't_wait_for (loop ())
  ;;

  let create ~slug ~argv ~sandbox ?(env = []) ?cwd ~rows ~cols () =
    let exec_argv = Sandbox_policy.wrap_argv sandbox ~cmd:argv in
    let pty = Ixtty_pty.spawn ~argv:exec_argv ~env ?cwd ~rows ~cols () in
    let vt = Ixtty_vt.Default.create ~scrollback_lines:2000 ~rows ~cols () in
    let async_fd =
      Fd.create
        Fd.Kind.Fifo
        (Ixtty_pty.master_fd pty)
        (Info.of_string (sprintf "ixtty-pty-%s" slug))
    in
    let now = Time_float.now () in
    let t =
      { slug
      ; pty
      ; async_fd
      ; vt
      ; argv
      ; cwd
      ; sandbox
      ; raw_ring = Byte_ring.create ~max_bytes:(512 * 1024)
      ; started_at = now
      ; running = true
      ; exit_status = None
      ; last_output_at = now
      ; last_activity_at = now
      ; seq = 0
      ; last_screen_lines = []
      ; last_bell_count = 0
      ; last_raw_seq = 0
      ; last_sb_total = 0
      ; attach_writers = []
      ; next_attach_id = 1
      ; waiters = []
      ; exited_ivar = Ivar.create ()
      ; closed_ivar = Ivar.create ()
      }
    in
    start_reader_loop t;
    t
  ;;

  let wait_settle t ~max_ms ~quiet_ms =
    let max_ms = Int.max 0 max_ms in
    if max_ms = 0
    then (
      reap_if_exited t;
      return ())
    else (
      let start_seq = t.seq in
      let deadline =
        Time_float.add (Time_float.now ()) (Time_float.Span.of_ms (Float.of_int max_ms))
      in
      let quiet_span = Time_float.Span.of_ms (Float.of_int (Int.max 10 quiet_ms)) in
      let rec loop () =
        reap_if_exited t;
        let now = Time_float.now () in
        let remaining = Time_float.diff deadline now in
        if (not t.running) || Time_float.Span.(remaining <= zero)
        then return ()
        else if t.seq > start_seq
        then (
          let since_out = Time_float.diff now t.last_output_at in
          if Time_float.Span.(since_out >= quiet_span)
          then return ()
          else (
            let wait_for =
              Time_float.Span.min remaining (Time_float.Span.( - ) quiet_span since_out)
            in
            let%bind () =
              Deferred.any_unit [ next_event t; Clock.after wait_for ]
            in
            loop ()))
        else (
          let%bind () = Deferred.any_unit [ next_event t; Clock.after remaining ] in
          loop ())
      in
      loop ())
  ;;

  let close t =
    reap_if_exited t;
    let%bind () =
      if t.running
      then (
        Ixtty_pty.killpg t.pty ~signal:`INT;
        let rec wait_dead ~steps =
          reap_if_exited t;
          if (not t.running) || steps <= 0
          then return ()
          else (
            let%bind () = Clock.after (Time_float.Span.of_ms 25.) in
            wait_dead ~steps:(steps - 1))
        in
        let%bind () = wait_dead ~steps:10 in
        let%bind () =
          if t.running
          then (
            Ixtty_pty.killpg t.pty ~signal:`TERM;
            wait_dead ~steps:16)
          else return ()
        in
        if t.running
        then (
          Ixtty_pty.killpg t.pty ~signal:`KILL;
          wait_dead ~steps:8)
        else return ())
      else return ()
    in
    Ivar.fill_if_empty t.exited_ivar ();
    Ivar.fill_if_empty t.closed_ivar ();
    notify_waiters t;
    let%bind () =
      if Fd.is_closed t.async_fd
      then return ()
      else Fd.close ~file_descriptor_handling:Fd.Do_not_close_file_descriptor t.async_fd
    in
    Ixtty_pty.close_master t.pty;
    return ()
  ;;

  let status_json t =
    reap_if_exited t;
    let snap = Ixtty_vt.Default.snapshot t.vt in
    let now = Time_float.now () in
    let idle_s = Time_float.Span.to_sec (Time_float.diff now t.last_activity_at) in
    let exit_code_json =
      match exit_code_of_status t.exit_status with
      | None -> `Null
      | Some c -> `Int c
    in
    `Assoc
      [ "session", `String t.slug
      ; "pid", `Int (Ixtty_pty.pid t.pty)
      ; "argv", `List (List.map t.argv ~f:(fun s -> `String s))
      ; "running", `Bool t.running
      ; "exit_code", exit_code_json
      ; "rows", `Int snap.rows
      ; "cols", `Int snap.cols
      ; "alt_screen", `Bool snap.alt_screen
      ; "title", `String snap.title
      ; "cursor", Screen.cursor_to_yojson snap.cursor
      ; "bell_count", `Int snap.bell_count
      ; "scrollback_count", `Int snap.scrollback_count
      ; "seq", `Int t.seq
      ; "idle_s", `Float (Float.round_decimal ~decimal_digits:2 idle_s)
      ; "sandbox", Sandbox_policy.to_yojson t.sandbox
      ]
  ;;

  let action_delta_json t =
    reap_if_exited t;
    let snap = Ixtty_vt.Default.snapshot t.vt in
    let changed = Screen.diff ~prev:t.last_screen_lines ~curr:snap.lines in
    let bell_delta = Int.max 0 (snap.bell_count - t.last_bell_count) in
    t.last_screen_lines <- snap.lines;
    t.last_bell_count <- snap.bell_count;
    let exit_code_json =
      match exit_code_of_status t.exit_status with
      | None -> `Null
      | Some c -> `Int c
    in
    let changed_json =
      List.map changed ~f:(fun (row, line) ->
        `Assoc [ "row", `Int row; "text", `String line ])
    in
    let changed_json, truncated =
      if List.length changed_json > 40
      then List.take changed_json 40, true
      else changed_json, false
    in
    `Assoc
      [ "session", `String t.slug
      ; "running", `Bool t.running
      ; "exit_code", exit_code_json
      ; "rows", `Int snap.rows
      ; "cols", `Int snap.cols
      ; "alt_screen", `Bool snap.alt_screen
      ; "title", `String snap.title
      ; "cursor", Screen.cursor_to_yojson snap.cursor
      ; "screen_changed", `Bool (not (List.is_empty changed))
      ; "changed_lines", `List changed_json
      ; "changed_lines_truncated", `Bool truncated
      ; "bell_delta", `Int bell_delta
      ; "seq", `Int t.seq
      ]
  ;;
end

type daemon_state =
  { config : daemon_config
  ; sessions : Session.t String.Table.t
  ; started_at : Time_float.t
  ; mutable last_rpc_at : Time_float.t
  ; shutdown_ivar : unit Ivar.t
  }

let env_err ?next ~code ~message () =
  Envelope.failure ?next ~domain:Error_domain.Environment ~code ~message ()
;;

let contract_err ?next ~code ~message () =
  Envelope.failure ?next ~domain:Error_domain.Contract ~code ~message ()
;;

let target_err ?next ?details ~code ~message () =
  Envelope.failure ?next ?details ~domain:Error_domain.Target ~code ~message ()
;;

let timeout_err ?next ?details ~code ~message () =
  Envelope.failure ?next ?details ~domain:Error_domain.Timeout ~code ~message ()
;;

let lookup_session st slug =
  match Hashtbl.find st.sessions slug with
  | Some s -> Ok s
  | None ->
    Error
      (target_err
         ~code:"SESSION_NOT_FOUND"
         ~message:(sprintf "No active session named '%s'" slug)
         ~next:(sprintf "Start one with: ixtty open --session %s -- <command>" slug)
         ())
;;

let handle_open
      st
      ~is_admin
      slug
      ~argv
      ~rows
      ~cols
      ~cwd
      ~env
      ~wait_ms
      ~replace
      ~unsandboxed
  =
  if unsandboxed && not is_admin
  then
    return
      (contract_err
         ~code:"SANDBOX_BYPASS_DENIED"
         ~message:"Unsandboxed sessions cannot be opened over the agent socket."
         ~next:
           "Open unsandboxed sessions only from the host outside the sandbox with `ixtty open \
            --unsandboxed` (for example via host-approved `no_sandbox` execution in ellama)."
         ())
  else if unsandboxed && not st.config.allow_unsandboxed_admin
  then
    return
      (contract_err
         ~code:"UNSANDBOXED_FORBIDDEN"
         ~message:"This host daemon was started with --forbid-unsandboxed."
         ())
  else if List.is_empty argv
  then return (contract_err ~code:"EMPTY_COMMAND" ~message:"No command provided to open" ())
  else if rows < 1 || rows > 500 || cols < 1 || cols > 500
  then
    return
      (contract_err
         ~code:"INVALID_DIMENSIONS"
         ~message:(sprintf "Invalid terminal size %dx%d (must be 1..500)" rows cols)
         ())
  else (
    let cwd_check =
      match cwd with
      | None -> Ok None
      | Some d ->
        (match canonicalize_dir d with
         | Error e -> Error e
         | Ok real_d ->
           (match Sandbox_policy.check_cwd_allowed ~allow_roots:st.config.allow_cwds ~cwd:real_d with
            | Error e -> Error e
            | Ok () -> Ok (Some real_d)))
    in
    match cwd_check with
    | Error msg ->
      return (contract_err ~code:"CWD_NOT_ALLOWED" ~message:msg ())
    | Ok resolved_cwd ->
      let existing = Hashtbl.find st.sessions slug in
      let%bind can_open =
        match existing with
        | None -> return (Ok ())
        | Some prev ->
          Session.reap_if_exited prev;
          if replace || not prev.running
          then (
            let%bind () = Session.close prev in
            Hashtbl.remove st.sessions slug;
            return (Ok ()))
          else
            return
              (Error
                 (contract_err
                    ~code:"SESSION_ALREADY_OPEN"
                    ~message:(sprintf "Session '%s' is already running (pid %d)" slug (Ixtty_pty.pid prev.pty))
                    ~next:
                      (sprintf
                         "Use `ixtty close --session %s`, pass `--replace`, or pick another `--session` name."
                         slug)
                    ()))
      in
      (match can_open with
       | Error env_fail -> return env_fail
       | Ok () ->
         (try
            let session_sandbox =
              if unsandboxed
              then { Sandbox_policy.mode_name = "none"; strategy = Direct }
              else prepare_srt_pty_sandbox st.config.sandbox
            in
            let session =
              Session.create
                ~slug
                ~argv
                ~sandbox:session_sandbox
                ~env
                ?cwd:resolved_cwd
                ~rows
                ~cols
                ()
            in
            Hashtbl.set st.sessions ~key:slug ~data:session;
            let%bind () = Session.wait_settle session ~max_ms:wait_ms ~quiet_ms:40 in
            Session.reap_if_exited session;
            let snap = Ixtty_vt.Default.snapshot session.vt in
            session.last_screen_lines <- snap.lines;
            session.last_bell_count <- snap.bell_count;
            let exit_code_json =
              match Session.exit_code_of_status session.exit_status with
              | None -> `Null
              | Some c -> `Int c
            in
            return
              (Envelope.success
                 (`Assoc
                   [ "session", `String slug
                   ; "pid", `Int (Ixtty_pty.pid session.pty)
                   ; "running", `Bool session.running
                   ; "exit_code", exit_code_json
                   ; "rows", `Int snap.rows
                   ; "cols", `Int snap.cols
                   ; "alt_screen", `Bool snap.alt_screen
                   ; "title", `String snap.title
                   ; "cursor", Screen.cursor_to_yojson snap.cursor
                   ; "sandbox", Sandbox_policy.to_yojson session.sandbox
                   ; "screen", `String (Screen.plain_text snap)
                   ; "seq", `Int session.seq
                   ]))
          with
          | Core_unix.Unix_error (err, fn, _) ->
            let msg = sprintf "%s failed: %s" fn (Core_unix.Error.message err) in
            let next =
              match err with
              | EPERM | EACCES | ENOENT when String.equal fn "openpty" ->
                Some
                  "PTY allocation failed (likely inside a sandbox). Ask the user to start the \
                   host daemon outside the sandbox with `ixtty serve`, then retry."
              | _ -> None
            in
            return (env_err ?next ~code:"PTY_OPEN_FAILED" ~message:msg ())
          | exn ->
            return
              (env_err
                 ~code:"PTY_OPEN_FAILED"
                 ~message:(Exn.to_string exn)
                 ()))))
;;

let handle_screen st slug ~format ~scrollback ~diff ~max_lines ~row ~rect =
  match lookup_session st slug with
  | Error e -> return e
  | Ok s ->
    s.last_activity_at <- Time_float.now ();
    Session.reap_if_exited s;
    let snap = Ixtty_vt.Default.snapshot s.vt in
    let prev_lines = s.last_screen_lines in
    s.last_screen_lines <- snap.lines;
    s.last_bell_count <- snap.bell_count;
    let exit_code_json =
      match Session.exit_code_of_status s.exit_status with
      | None -> `Null
      | Some c -> `Int c
    in
    let base_fields =
      [ "session", `String slug
      ; "running", `Bool s.running
      ; "exit_code", exit_code_json
      ; "rows", `Int snap.rows
      ; "cols", `Int snap.cols
      ; "alt_screen", `Bool snap.alt_screen
      ; "title", `String snap.title
      ; "cursor", Screen.cursor_to_yojson snap.cursor
      ; "bell_count", `Int snap.bell_count
      ; "scrollback_count", `Int snap.scrollback_count
      ; "seq", `Int s.seq
      ]
    in
    if diff
    then (
      let changed = Screen.diff ~prev:prev_lines ~curr:snap.lines in
      let changed_json =
        List.map changed ~f:(fun (r, text) -> `Assoc [ "row", `Int r; "text", `String text ])
      in
      return
        (Envelope.success
           (`Assoc
             (base_fields
              @ [ "diff", `Bool true
                ; "screen_changed", `Bool (not (List.is_empty changed))
                ; "changed_lines", `List changed_json
                ]))))
    else (
      match format with
      | Plain ->
        let sb =
          if scrollback > 0
          then Ixtty_vt.Default.scrollback s.vt ~max_lines:scrollback
          else []
        in
        let all_lines = sb @ snap.lines in
        let lines, truncated =
          match max_lines with
          | Some m -> Bounds.truncate_lines ~max_lines:m all_lines
          | None -> all_lines, false
        in
        let text, bytes_trunc =
          Bounds.truncate_bytes ~max_bytes:65536 (String.concat ~sep:"\n" lines)
        in
        return
          (Envelope.success
             (`Assoc
               (base_fields
                @ [ "format", `String "plain"
                  ; "text", `String text
                  ; "scrollback_included", `Int (List.length sb)
                  ; "truncated", `Bool (truncated || bytes_trunc)
                  ])))
      | Styled ->
        let styled = Screen.styled_lines snap in
        let styled_json =
          List.map styled ~f:(fun (r, spans) ->
            `Assoc
              [ "row", `Int r
              ; "spans", `List (List.map spans ~f:Screen.styled_span_to_yojson)
              ])
        in
        return
          (Envelope.success
             (`Assoc
               (base_fields
                @ [ "format", `String "styled"
                  ; "text", `String (Screen.plain_text snap)
                  ; "styled_rows", `List styled_json
                  ])))
      | Cells ->
        let r1, c1, r2, c2 =
          match rect, row with
          | Some { r1; c1; r2; c2 }, _ -> r1, c1, r2, c2
          | None, Some r -> r, 0, r, snap.cols - 1
          | None, None -> 0, 0, Int.min (snap.rows - 1) 4, snap.cols - 1
        in
        let r1 = Int.clamp_exn r1 ~min:0 ~max:(Int.max 0 (snap.rows - 1)) in
        let r2 = Int.clamp_exn r2 ~min:r1 ~max:(Int.max 0 (snap.rows - 1)) in
        let c1 = Int.clamp_exn c1 ~min:0 ~max:(Int.max 0 (snap.cols - 1)) in
        let c2 = Int.clamp_exn c2 ~min:c1 ~max:(Int.max 0 (snap.cols - 1)) in
        let cells_acc = ref [] in
        let count = ref 0 in
        let cap = 400 in
        for r = r1 to r2 do
          for c = c1 to c2 do
            if !count < cap
            then (
              cells_acc := Screen.cell_to_yojson ~row:r ~col:c snap.cells.(r).(c) :: !cells_acc;
              incr count)
          done
        done;
        let total = (r2 - r1 + 1) * (c2 - c1 + 1) in
        return
          (Envelope.success
             (`Assoc
               (base_fields
                @ [ "format", `String "cells"
                  ; "rect", `Assoc [ "r1", `Int r1; "c1", `Int c1; "r2", `Int r2; "c2", `Int c2 ]
                  ; "cells", `List (List.rev !cells_acc)
                  ; "truncated", `Bool (total > cap)
                  ]))))
;;

let handle_send st slug ~text ~enter ~paste ~wait_ms =
  match lookup_session st slug with
  | Error e -> return e
  | Ok s ->
    Session.reap_if_exited s;
    if not s.running
    then
      return
        (target_err
           ~code:"SESSION_EXITED"
           ~message:(sprintf "Session '%s' has already exited" slug)
           ~next:(sprintf "Inspect with `ixtty screen --session %s` or reopen with `--replace`." slug)
           ())
    else (
      s.last_activity_at <- Time_float.now ();
      let payload =
        if paste then Ixtty_vt.Default.encode_paste s.vt text else text
      in
      let payload =
        if enter
        then payload ^ Ixtty_vt.Default.encode_key s.vt { key = Enter; shift = false; alt = false; ctrl = false }
        else payload
      in
      match Ixtty_pty.write_all s.pty payload with
      | Error e -> return (env_err ~code:"PTY_WRITE_FAILED" ~message:e ())
      | Ok () ->
        let%bind () = Session.wait_settle s ~max_ms:wait_ms ~quiet_ms:40 in
        return (Envelope.success (Session.action_delta_json s)))
;;

let handle_key st slug ~keys ~repeat ~wait_ms =
  if List.is_empty keys
  then return (contract_err ~code:"EMPTY_KEYS" ~message:"Provide at least one key name" ())
  else if repeat < 1 || repeat > 200
  then return (contract_err ~code:"INVALID_REPEAT" ~message:"--repeat must be between 1 and 200" ())
  else (
    match lookup_session st slug with
    | Error e -> return e
    | Ok s ->
      Session.reap_if_exited s;
      if not s.running
      then
        return
          (target_err
             ~code:"SESSION_EXITED"
             ~message:(sprintf "Session '%s' has already exited" slug)
             ())
      else (
        s.last_activity_at <- Time_float.now ();
        let parsed = List.map keys ~f:Key_spec.parse |> Result.all in
        match parsed with
        | Error msg -> return (contract_err ~code:"INVALID_KEY" ~message:msg ())
        | Ok specs ->
          let buf = Buffer.create 32 in
          for _ = 1 to repeat do
            List.iter specs ~f:(fun spec ->
              Buffer.add_string buf (Ixtty_vt.Default.encode_key s.vt spec))
          done;
          (match Ixtty_pty.write_all s.pty (Buffer.contents buf) with
           | Error e -> return (env_err ~code:"PTY_WRITE_FAILED" ~message:e ())
           | Ok () ->
             let%bind () = Session.wait_settle s ~max_ms:wait_ms ~quiet_ms:40 in
             return (Envelope.success (Session.action_delta_json s)))))
;;

let regex_matches re text =
  try
    ignore (Str.search_forward re text 0 : int);
    true
  with
  | Stdlib.Not_found -> false
;;

let handle_wait st slug ~text ~regex ~gone ~alt_screen ~idle_ms ~wait_exit ~timeout_ms =
  match lookup_session st slug with
  | Error e -> return e
  | Ok s ->
    let compiled_re =
      match regex with
      | None -> Ok None
      | Some pat ->
        (try Ok (Some (Str.regexp pat)) with
         | Failure msg -> Error (sprintf "Invalid regex '%s': %s" pat msg))
    in
    (match compiled_re with
     | Error msg -> return (contract_err ~code:"INVALID_REGEX" ~message:msg ())
     | Ok re_opt ->
       let has_cond =
         Option.is_some text
         || Option.is_some re_opt
         || Option.is_some gone
         || Option.is_some alt_screen
         || Option.is_some idle_ms
         || wait_exit
       in
       if not has_cond
       then
         return
           (contract_err
              ~code:"NO_WAIT_CONDITION"
              ~message:
                "Specify at least one condition (--text, --regex, --gone, --alt-screen, --idle-ms, \
                 or --exit)"
              ())
       else (
         let start = Time_float.now () in
         let timeout_ms = Int.clamp_exn timeout_ms ~min:10 ~max:300_000 in
         let deadline =
           Time_float.add start (Time_float.Span.of_ms (Float.of_int timeout_ms))
         in
         let check_now () =
           Session.reap_if_exited s;
           let snap = Ixtty_vt.Default.snapshot s.vt in
           let plain = Screen.plain_text snap in
           let ok_text =
             match text with
             | None -> true
             | Some needle -> String.is_substring plain ~substring:needle
           in
           let ok_regex =
             match re_opt with
             | None -> true
             | Some re -> regex_matches re plain
           in
           let ok_gone =
             match gone with
             | None -> true
             | Some needle -> not (String.is_substring plain ~substring:needle)
           in
           let ok_alt =
             match alt_screen with
             | None -> true
             | Some expected -> Bool.equal snap.alt_screen expected
           in
           let ok_exit = (not wait_exit) || not s.running in
           let ok_idle, idle_remaining =
             match idle_ms with
             | None -> true, None
             | Some ms ->
               let need = Time_float.Span.of_ms (Float.of_int (Int.max 1 ms)) in
               let elapsed_idle = Time_float.diff (Time_float.now ()) s.last_output_at in
               if Time_float.Span.(elapsed_idle >= need) || not s.running
               then true, None
               else false, Some (Time_float.Span.( - ) need elapsed_idle)
           in
           ( ok_text && ok_regex && ok_gone && ok_alt && ok_exit && ok_idle
           , idle_remaining
           , snap )
         in
         let rec loop () =
           let matched, idle_rem, snap = check_now () in
           let now = Time_float.now () in
           let elapsed_ms = Int.of_float (Time_float.Span.to_ms (Time_float.diff now start)) in
           if matched
           then (
             s.last_screen_lines <- snap.lines;
             s.last_bell_count <- snap.bell_count;
             let exit_code_json =
               match Session.exit_code_of_status s.exit_status with
               | None -> `Null
               | Some c -> `Int c
             in
             return
               (Envelope.success
                  (`Assoc
                    [ "session", `String slug
                    ; "matched", `Bool true
                    ; "elapsed_ms", `Int elapsed_ms
                    ; "running", `Bool s.running
                    ; "exit_code", exit_code_json
                    ; "alt_screen", `Bool snap.alt_screen
                    ; "cursor", Screen.cursor_to_yojson snap.cursor
                    ; "screen", `String (Screen.plain_text snap)
                    ; "seq", `Int s.seq
                    ])))
           else (
             let remaining = Time_float.diff deadline now in
             if Time_float.Span.(remaining <= zero)
             then (
               let details =
                 `Assoc
                   [ "elapsed_ms", `Int elapsed_ms
                   ; "running", `Bool s.running
                   ; "alt_screen", `Bool snap.alt_screen
                   ; "cursor", Screen.cursor_to_yojson snap.cursor
                   ; "screen", `String (Screen.plain_text snap)
                   ]
               in
               return
                 (timeout_err
                    ~code:"WAIT_TIMEOUT"
                    ~message:(sprintf "Timed out after %dms waiting for condition" timeout_ms)
                    ~details
                    ~next:"Inspect the screen in error.details or send keys / resize / increase --timeout-ms."
                    ()))
             else (
               let step_wait =
                 match idle_rem with
                 | Some ir -> Time_float.Span.min remaining ir
                 | None -> Time_float.Span.min remaining (Time_float.Span.of_ms 250.)
               in
               let%bind () =
                 Deferred.any_unit [ Session.next_event s; Clock.after step_wait ]
               in
               loop ()))
         in
         loop ()))
;;

let handle_resize st slug ~rows ~cols ~wait_ms =
  if rows < 1 || rows > 500 || cols < 1 || cols > 500
  then
    return
      (contract_err
         ~code:"INVALID_DIMENSIONS"
         ~message:(sprintf "Invalid terminal size %dx%d (must be 1..500)" rows cols)
         ())
  else (
    match lookup_session st slug with
    | Error e -> return e
    | Ok s ->
      s.last_activity_at <- Time_float.now ();
      (try
         Ixtty_vt.Default.resize s.vt ~rows ~cols;
         Ixtty_pty.set_winsize s.pty ~rows ~cols
       with
       | exn ->
         ignore (exn : Exn.t));
      let%bind () = Session.wait_settle s ~max_ms:wait_ms ~quiet_ms:40 in
      return (Envelope.success (Session.action_delta_json s)))
;;

let handle_signal st slug ~signal =
  match lookup_session st slug with
  | Error e -> return e
  | Ok s ->
    s.last_activity_at <- Time_float.now ();
    Session.reap_if_exited s;
    if s.running then Ixtty_pty.killpg s.pty ~signal;
    let%bind () = Session.wait_settle s ~max_ms:150 ~quiet_ms:40 in
    return
      (Envelope.success
         (`Assoc
           [ "session", `String slug
           ; "signal", `String (signal_to_string signal)
           ; "status", Session.status_json s
           ]))
;;

let handle_inspect st slug ~row ~col ~rect ~text =
  match lookup_session st slug with
  | Error e -> return e
  | Ok s ->
    s.last_activity_at <- Time_float.now ();
    Session.reap_if_exited s;
    let snap = Ixtty_vt.Default.snapshot s.vt in
    let base =
      [ "session", `String slug
      ; "rows", `Int snap.rows
      ; "cols", `Int snap.cols
      ; "alt_screen", `Bool snap.alt_screen
      ; "title", `String snap.title
      ; "mouse_mode", `Int snap.mouse_mode
      ; "cursor", Screen.cursor_to_yojson snap.cursor
      ]
    in
    match text, rect, row, col with
    | Some needle, _, _, _ ->
      let matches =
        Screen.find_text snap ~needle
        |> List.map ~f:(fun (r, c, span) ->
          `Assoc
            [ "row", `Int r
            ; "col", `Int c
            ; "span", Screen.styled_span_to_yojson span
            ])
      in
      return
        (Envelope.success
           (`Assoc
             (base
              @ [ "query", `String needle
                ; "match_count", `Int (List.length matches)
                ; "matches", `List matches
                ])))
    | None, Some { r1; c1; r2; c2 }, _, _ ->
      let r1 = Int.clamp_exn r1 ~min:0 ~max:(Int.max 0 (snap.rows - 1)) in
      let r2 = Int.clamp_exn r2 ~min:r1 ~max:(Int.max 0 (snap.rows - 1)) in
      let c1 = Int.clamp_exn c1 ~min:0 ~max:(Int.max 0 (snap.cols - 1)) in
      let c2 = Int.clamp_exn c2 ~min:c1 ~max:(Int.max 0 (snap.cols - 1)) in
      let cells = ref [] in
      let cap = 200 in
      for r = r1 to r2 do
        for c = c1 to c2 do
          if List.length !cells < cap
          then cells := Screen.cell_to_yojson ~row:r ~col:c snap.cells.(r).(c) :: !cells
        done
      done;
      return
        (Envelope.success
           (`Assoc
             (base
              @ [ "rect", `Assoc [ "r1", `Int r1; "c1", `Int c1; "r2", `Int r2; "c2", `Int c2 ]
                ; "cells", `List (List.rev !cells)
                ])))
    | None, None, Some r, Some c ->
      if r < 0 || r >= snap.rows || c < 0 || c >= snap.cols
      then
        return
          (contract_err
             ~code:"OUT_OF_BOUNDS"
             ~message:(sprintf "Position (%d, %d) out of bounds for %dx%d" r c snap.rows snap.cols)
             ())
      else
        return
          (Envelope.success
             (`Assoc
               (base
                @ [ "cell", Screen.cell_to_yojson ~row:r ~col:c snap.cells.(r).(c)
                  ; "line", `String (List.nth_exn snap.lines r)
                  ])))
    | None, None, Some r, None ->
      if r < 0 || r >= snap.rows
      then
        return
          (contract_err
             ~code:"OUT_OF_BOUNDS"
             ~message:(sprintf "Row %d out of bounds for %d rows" r snap.rows)
             ())
      else (
        let spans = Screen.styled_spans_of_row snap.cells.(r) in
        return
          (Envelope.success
             (`Assoc
               (base
                @ [ "row", `Int r
                  ; "text", `String (List.nth_exn snap.lines r)
                  ; "spans", `List (List.map spans ~f:Screen.styled_span_to_yojson)
                  ]))))
    | None, None, None, _ ->
      let highlights =
        let hs = Screen.detect_highlights snap in
        List.take hs 50
        |> List.map ~f:(fun (r, span) ->
          `Assoc [ "row", `Int r; "span", Screen.styled_span_to_yojson span ])
      in
      let cursor_cell =
        let r = Int.clamp_exn snap.cursor.row ~min:0 ~max:(Int.max 0 (snap.rows - 1)) in
        let c = Int.clamp_exn snap.cursor.col ~min:0 ~max:(Int.max 0 (snap.cols - 1)) in
        Screen.cell_to_yojson ~row:r ~col:c snap.cells.(r).(c)
      in
      return
        (Envelope.success
           (`Assoc
             (base
              @ [ "cursor_cell", cursor_cell
                ; "highlights", `List highlights
                ; "truncated_rows", `List (List.map (Screen.truncated_rows snap) ~f:(fun r -> `Int r))
                ])))
;;

let handle_check
      st
      slug
      ~expect_text
      ~forbid_text
      ~expect_running
      ~expect_alt_screen
      ~no_truncated_lines
  =
  match lookup_session st slug with
  | Error e -> return e
  | Ok s ->
    s.last_activity_at <- Time_float.now ();
    Session.reap_if_exited s;
    let snap = Ixtty_vt.Default.snapshot s.vt in
    let plain = Screen.plain_text snap in
    let checks = ref [] in
    let add ~name ~passed ~detail =
      checks
      := `Assoc
           [ "check", `String name
           ; "passed", `Bool passed
           ; "detail", `String detail
           ]
         :: !checks
    in
    List.iter expect_text ~f:(fun needle ->
      let found = String.is_substring plain ~substring:needle in
      add
        ~name:(sprintf "expect_text:%s" needle)
        ~passed:found
        ~detail:(if found then "found on screen" else "not found on screen"));
    List.iter forbid_text ~f:(fun needle ->
      let absent = not (String.is_substring plain ~substring:needle) in
      add
        ~name:(sprintf "forbid_text:%s" needle)
        ~passed:absent
        ~detail:(if absent then "absent from screen" else "forbidden text appeared on screen"));
    Option.iter expect_running ~f:(fun exp ->
      let ok = Bool.equal s.running exp in
      add
        ~name:"expect_running"
        ~passed:ok
        ~detail:(sprintf "expected running=%b, actual running=%b" exp s.running));
    Option.iter expect_alt_screen ~f:(fun exp ->
      let ok = Bool.equal snap.alt_screen exp in
      add
        ~name:"expect_alt_screen"
        ~passed:ok
        ~detail:(sprintf "expected alt_screen=%b, actual alt_screen=%b" exp snap.alt_screen));
    if no_truncated_lines
    then (
      let bad_rows = Screen.truncated_rows snap in
      let ok = List.is_empty bad_rows in
      add
        ~name:"no_truncated_lines"
        ~passed:ok
        ~detail:
          (if ok
           then "no rows clipped at right edge"
           else
             sprintf
               "rows reaching right edge: %s"
               (String.concat ~sep:", " (List.map bad_rows ~f:Int.to_string))));
    let checks_list = List.rev !checks in
    let all_passed =
      List.for_all checks_list ~f:(function
        | `Assoc fields ->
          (match List.Assoc.find fields "passed" ~equal:String.equal with
           | Some (`Bool true) -> true
           | _ -> false)
        | _ -> false)
    in
    return
      (Envelope.success
         (`Assoc
           [ "session", `String slug
           ; "passed", `Bool all_passed
           ; "checks", `List checks_list
           ; "running", `Bool s.running
           ; "alt_screen", `Bool snap.alt_screen
           ]))
;;

let handle_logs st slug ~since_last ~tail ~raw ~max_bytes =
  match lookup_session st slug with
  | Error e -> return e
  | Ok s ->
    s.last_activity_at <- Time_float.now ();
    Session.reap_if_exited s;
    let max_bytes = Int.clamp_exn max_bytes ~min:256 ~max:(256 * 1024) in
    if raw
    then (
      let raw_data =
        if since_last
        then Byte_ring.concat_since s.raw_ring ~after_seq:s.last_raw_seq
        else Byte_ring.concat_all s.raw_ring
      in
      s.last_raw_seq <- Byte_ring.last_seq s.raw_ring;
      let escaped = Bounds.escape_raw_bytes raw_data in
      let text, truncated = Bounds.truncate_bytes ~max_bytes escaped in
      return
        (Envelope.success
           (`Assoc
             [ "session", `String slug
             ; "raw", `Bool true
             ; "text", `String text
             ; "truncated", `Bool truncated
             ; "seq", `Int s.seq
             ])))
    else (
      let snap = Ixtty_vt.Default.snapshot s.vt in
      let sb_total = Ixtty_vt.Default.scrollback_total s.vt in
      let sb_lines =
        if since_last
        then (
          let delta = Int.max 0 (sb_total - s.last_sb_total) in
          if delta = 0 then [] else Ixtty_vt.Default.scrollback s.vt ~max_lines:delta)
        else Ixtty_vt.Default.scrollback s.vt ~max_lines:2000
      in
      s.last_sb_total <- sb_total;
      let trimmed_screen =
        snap.lines
        |> List.rev
        |> List.drop_while ~f:(fun l -> String.is_empty (String.strip l))
        |> List.rev
      in
      let combined = sb_lines @ trimmed_screen in
      let lines =
        match tail with
        | Some n -> Bounds.tail_lines ~count:n combined
        | None -> combined
      in
      let text, truncated =
        Bounds.truncate_bytes ~max_bytes (String.concat ~sep:"\n" lines)
      in
      return
        (Envelope.success
           (`Assoc
             [ "session", `String slug
             ; "raw", `Bool false
             ; "line_count", `Int (List.length lines)
             ; "text", `String text
             ; "truncated", `Bool truncated
             ; "seq", `Int s.seq
             ])))
;;

let handle_close st slug ~all =
  if all
  then (
    let names = Hashtbl.keys st.sessions in
    let%bind () =
      Deferred.List.iter ~how:`Sequential names ~f:(fun name ->
        match Hashtbl.find_and_remove st.sessions name with
        | None -> return ()
        | Some s -> Session.close s)
    in
    if not st.config.is_host then Ivar.fill_if_empty st.shutdown_ivar ();
    return
      (Envelope.success
         (`Assoc
           [ "closed", `List (List.map names ~f:(fun n -> `String n))
           ; "count", `Int (List.length names)
           ])))
  else (
    match Hashtbl.find_and_remove st.sessions slug with
    | None ->
      return
        (Envelope.success
           (`Assoc [ "session", `String slug; "closed", `Bool false; "reason", `String "not_found" ]))
    | Some s ->
      let%bind () = Session.close s in
      if (not st.config.is_host) && Hashtbl.is_empty st.sessions
      then Ivar.fill_if_empty st.shutdown_ivar ();
      return
        (Envelope.success
           (`Assoc [ "session", `String slug; "closed", `Bool true ])))
;;

let handle_request st ~is_admin ~session_opt req =
  st.last_rpc_at <- Time_float.now ();
  let slug = Session_slug.sanitize (Option.value session_opt ~default:"default") in
  match req with
  | Open { argv; rows; cols; cwd; env; wait_ms; replace; unsandboxed } ->
    handle_open
      st
      ~is_admin
      slug
      ~argv
      ~rows
      ~cols
      ~cwd
      ~env
      ~wait_ms
      ~replace
      ~unsandboxed
  | Screen { format; scrollback; diff; max_lines; row; rect } ->
    handle_screen st slug ~format ~scrollback ~diff ~max_lines ~row ~rect
  | Send { text; enter; paste; wait_ms } ->
    handle_send st slug ~text ~enter ~paste ~wait_ms
  | Key { keys; repeat; wait_ms } ->
    handle_key st slug ~keys ~repeat ~wait_ms
  | Wait { text; regex; gone; alt_screen; idle_ms; wait_exit; timeout_ms } ->
    handle_wait st slug ~text ~regex ~gone ~alt_screen ~idle_ms ~wait_exit ~timeout_ms
  | Resize { rows; cols; wait_ms } ->
    handle_resize st slug ~rows ~cols ~wait_ms
  | Signal { signal } -> handle_signal st slug ~signal
  | Inspect { row; col; rect; text } ->
    handle_inspect st slug ~row ~col ~rect ~text
  | Check { expect_text; forbid_text; expect_running; expect_alt_screen; no_truncated_lines } ->
    handle_check
      st
      slug
      ~expect_text
      ~forbid_text
      ~expect_running
      ~expect_alt_screen
      ~no_truncated_lines
  | Logs { since_last; tail; raw; max_bytes } ->
    handle_logs st slug ~since_last ~tail ~raw ~max_bytes
  | Status ->
    (match lookup_session st slug with
     | Error e -> return e
     | Ok s -> return (Envelope.success (Session.status_json s)))
  | Sessions ->
    let list =
      Hashtbl.data st.sessions
      |> List.sort ~compare:(fun a b -> String.compare a.slug b.slug)
      |> List.map ~f:Session.status_json
    in
    return
      (Envelope.success
         (`Assoc
           [ "count", `Int (List.length list)
           ; "sessions", `List list
           ; "sandbox", Sandbox_policy.to_yojson st.config.sandbox
           ]))
  | Handoff { reason } ->
    (match lookup_session st slug with
     | Error e -> return e
     | Ok s ->
       let cmd = sprintf "ixtty attach --session %s" slug in
       let reason_str =
         Option.value reason ~default:"Interactive user input requested"
       in
       return
         (Envelope.success
            ~next:
              (sprintf
                 "Ask the user to run `%s` (press Ctrl+] to detach when done), then check `ixtty \
                  screen --session %s`."
                 cmd
                 slug)
            (`Assoc
              [ "session", `String slug
              ; "handoff", `Bool true
              ; "reason", `String reason_str
              ; "attach_command", `String cmd
              ; "detach_key", `String "Ctrl+]"
              ; "running", `Bool s.running
              ])))
  | Close { all } -> handle_close st slug ~all
  | Host_status ->
    let uptime_s =
      Time_float.Span.to_sec (Time_float.diff (Time_float.now ()) st.started_at)
    in
    let sessions =
      Hashtbl.data st.sessions
      |> List.sort ~compare:(fun a b -> String.compare a.slug b.slug)
      |> List.map ~f:Session.status_json
    in
    let admin_sock_json =
      match st.config.admin_socket_path with
      | Some p when st.config.allow_unsandboxed_admin -> `String p
      | _ -> `Null
    in
    return
      (Envelope.success
         (`Assoc
           [ "host_daemon", `Bool st.config.is_host
           ; "pid", `Int (Core_unix.getpid () |> Pid.to_int)
           ; "socket", `String st.config.socket_path
           ; "admin_socket", admin_sock_json
           ; "allow_unsandboxed_admin", `Bool st.config.allow_unsandboxed_admin
           ; "sandbox", Sandbox_policy.to_yojson st.config.sandbox
           ; "allow_cwds", `List (List.map st.config.allow_cwds ~f:(fun d -> `String d))
           ; "uptime_s", `Float (Float.round_decimal ~decimal_digits:1 uptime_s)
           ; "session_count", `Int (List.length sessions)
           ; "sessions", `List sessions
           ]))
  | Host_shutdown ->
    let names = Hashtbl.keys st.sessions in
    let%bind () =
      Deferred.List.iter ~how:`Sequential names ~f:(fun name ->
        match Hashtbl.find_and_remove st.sessions name with
        | None -> return ()
        | Some s -> Session.close s)
    in
    Ivar.fill_if_empty st.shutdown_ivar ();
    return
      (Envelope.success
         (`Assoc
           [ "shutdown", `Bool true
           ; "closed_sessions", `Int (List.length names)
           ]))
;;

let handle_attach_stream st ~slug ~rows ~cols reader writer =
  match lookup_session st slug with
  | Error env_err ->
    Writer.write_line writer (Envelope.to_json_string env_err);
    Writer.flushed writer
  | Ok s ->
    Session.reap_if_exited s;
    let ack =
      Envelope.success
        (`Assoc
          [ "attached", `Bool true
          ; "session", `String slug
          ; "running", `Bool s.running
          ; "detach_key", `String "Ctrl+]"
          ])
    in
    Writer.write_line writer (Envelope.to_json_string ack);
    let%bind () = Writer.flushed writer in
    if s.running
    then (
      match rows, cols with
      | Some r, Some c when r > 0 && c > 0 ->
        (try
           Ixtty_vt.Default.resize s.vt ~rows:r ~cols:c;
           Ixtty_pty.set_winsize s.pty ~rows:r ~cols:c
         with
         | _ -> ())
      | _ -> ());
    (* Replay initial screen so the attaching user immediately sees current state *)
    let snap = Ixtty_vt.Default.snapshot s.vt in
    let plain =
      String.substr_replace_all (Screen.plain_text snap) ~pattern:"\n" ~with_:"\r\n"
    in
    let banner =
      if snap.alt_screen
      then ""
      else if s.running
      then sprintf "[ixtty: attached to '%s' — press Ctrl+] to detach]\r\n" slug
      else sprintf "[ixtty: session '%s' already exited]\r\n" slug
    in
    Writer.write writer ("\x1b[2J\x1b[H" ^ banner ^ plain);
    if not s.running
    then Writer.flushed writer
    else (
      let id = s.next_attach_id in
      s.next_attach_id <- id + 1;
      let push_chunk chunk =
        if not (Writer.is_closed writer) then Writer.write writer chunk
      in
      s.attach_writers <- (id, push_chunk) :: s.attach_writers;
      let buf = Bytes.create 4096 in
      let rec read_client () =
        match%bind
          Deferred.choose
            [ Deferred.choice (Reader.read reader buf) (fun r -> `Read r)
            ; Deferred.choice (Ivar.read s.exited_ivar) (fun () -> `Exited)
            ; Deferred.choice (Ivar.read s.closed_ivar) (fun () -> `Closed)
            ]
        with
        | `Exited | `Closed | `Read `Eof -> return ()
        | `Read (`Ok n) ->
          let chunk = Bytes.To_string.sub buf ~pos:0 ~len:n in
          ignore (Ixtty_pty.write_all s.pty chunk : (unit, string) Result.t);
          s.last_activity_at <- Time_float.now ();
          read_client ()
      in
      let%bind () = read_client () in
      s.attach_writers <- List.filter s.attach_writers ~f:(fun (wid, _) -> wid <> id);
      if not (Writer.is_closed writer) then Writer.flushed writer else return ())
;;

let acquire_lock_with_retry ~lock_path ~attempts =
  let lock_fd =
    Core_unix.openfile
      lock_path
      ~mode:[ Core_unix.O_RDWR; Core_unix.O_CREAT; Core_unix.O_CLOEXEC ]
      ~perm:0o600
  in
  let rec loop left =
    let locked =
      try Core_unix.flock lock_fd Core_unix.Flock_command.lock_exclusive with
      | _ -> false
    in
    if locked
    then return (Some lock_fd)
    else if left <= 0
    then (
      (try Core_unix.close lock_fd with _ -> ());
      return None)
    else (
      let%bind () = Clock.after (Time_float.Span.of_ms 30.) in
      loop (left - 1))
  in
  loop attempts
;;

let run_server (config : daemon_config) =
  Paths.ensure_dir (Filename.dirname config.socket_path);
  Paths.ensure_dir (Filename.dirname config.lock_path);
  match%bind acquire_lock_with_retry ~lock_path:config.lock_path ~attempts:20 with
  | None ->
    eprintf "ixtty: failed to acquire lock %s\n%!" config.lock_path;
    return (Error "Daemon lock already held")
  | Some lock_fd ->
    (try Core_unix.unlink config.socket_path with _ -> ());
    let now = Time_float.now () in
    let st =
      { config
      ; sessions = String.Table.create ()
      ; started_at = now
      ; last_rpc_at = now
      ; shutdown_ivar = Ivar.create ()
      }
    in
    let seq = Throttle.Sequencer.create ~continue_on_error:true () in
    let make_handler ~is_admin _addr reader writer =
      match%bind Reader.read_line reader with
      | `Eof -> return ()
      | `Ok line ->
        (match Yojson.Safe.from_string line with
         | exception exn ->
           let resp =
             Envelope.failure
               ~domain:Error_domain.Protocol
               ~code:"INVALID_JSON"
               ~message:(Exn.to_string exn)
               ()
           in
           Writer.write_line writer (Envelope.to_json_string resp);
           Writer.flushed writer
         | `Assoc fields as json ->
           let is_attach =
             match List.Assoc.find fields "op" ~equal:String.equal with
             | Some (`String "attach") -> true
             | _ -> false
           in
           if is_attach
           then (
             let slug =
               match List.Assoc.find fields "session" ~equal:String.equal with
               | Some (`String s) -> Session_slug.sanitize s
               | _ -> "default"
             in
             let rows =
               match List.Assoc.find fields "rows" ~equal:String.equal with
               | Some (`Int n) -> Some n
               | _ -> None
             in
             let cols =
               match List.Assoc.find fields "cols" ~equal:String.equal with
               | Some (`Int n) -> Some n
               | _ -> None
             in
             handle_attach_stream st ~slug ~rows ~cols reader writer)
           else (
             let%bind resp =
               match request_of_yojson json with
               | Error msg ->
                 return
                   (Envelope.failure
                      ~domain:Error_domain.Protocol
                      ~code:"INVALID_REQUEST"
                      ~message:msg
                      ())
               | Ok (session_opt, req) ->
                 Throttle.enqueue seq (fun () ->
                   handle_request st ~is_admin ~session_opt req)
             in
             Writer.write_line writer (Envelope.to_json_string resp);
             Writer.flushed writer)
         | _ ->
           let resp =
             Envelope.failure
               ~domain:Error_domain.Protocol
               ~code:"INVALID_REQUEST"
               ~message:"Request must be a JSON object"
               ()
           in
           Writer.write_line writer (Envelope.to_json_string resp);
           Writer.flushed writer)
    in
    let%bind server =
      Tcp.Server.create
        ~on_handler_error:`Ignore
        (Tcp.Where_to_listen.of_file config.socket_path)
        (make_handler ~is_admin:false)
    in
    (try Core_unix.chmod config.socket_path ~perm:0o600 with _ -> ());
    let%bind admin_server_opt =
      match config.admin_socket_path with
      | Some admin_sock when config.is_host && config.allow_unsandboxed_admin ->
        Paths.ensure_dir (Filename.dirname admin_sock);
        (try Core_unix.unlink admin_sock with _ -> ());
        let%map srv =
          Tcp.Server.create
            ~on_handler_error:`Ignore
            (Tcp.Where_to_listen.of_file admin_sock)
            (make_handler ~is_admin:true)
        in
        (try Core_unix.chmod admin_sock ~perm:0o600 with _ -> ());
        Some (admin_sock, srv)
      | _ -> return None
    in
    (* Idle watchdog when idle_timeout_s > 0 *)
    if config.idle_timeout_s > 0
    then
      Clock.every'
        ~stop:(Ivar.read st.shutdown_ivar)
        (Time_float.Span.of_sec 5.)
        (fun () ->
          let now = Time_float.now () in
          let any_running =
            Hashtbl.exists st.sessions ~f:(fun s ->
              Session.reap_if_exited s;
              s.running)
          in
          let idle_sec = Time_float.Span.to_sec (Time_float.diff now st.last_rpc_at) in
          if (not any_running) && Float.(idle_sec >= Float.of_int config.idle_timeout_s)
          then Ivar.fill_if_empty st.shutdown_ivar ();
          return ());
    Signal.handle Signal.terminating ~f:(fun _ -> Ivar.fill_if_empty st.shutdown_ivar ());
    let%bind () = Ivar.read st.shutdown_ivar in
    let%bind () = Tcp.Server.close server in
    let%bind () =
      match admin_server_opt with
      | None -> return ()
      | Some (admin_sock, srv) ->
        let%map () = Tcp.Server.close srv in
        (try Core_unix.unlink admin_sock with _ -> ())
    in
    let remaining = Hashtbl.data st.sessions in
    Hashtbl.clear st.sessions;
    let%bind () = Deferred.List.iter ~how:`Sequential remaining ~f:Session.close in
    (try Core_unix.unlink config.socket_path with _ -> ());
    (try Core_unix.close lock_fd with _ -> ());
    return (Ok ())
;;

(* Client-side socket communication *)

let send_raw_json ~sock_path ?(timeout_s = 30.) json_str =
  let where = Tcp.Where_to_connect.of_file sock_path in
  let connect_and_rpc () =
    Tcp.with_connection where (fun _sock reader writer ->
      Writer.write_line writer json_str;
      let%bind () = Writer.flushed writer in
      match%map Reader.read_line reader with
      | `Eof -> Error "Daemon closed connection without a response"
      | `Ok line -> Ok line)
  in
  match%map
    Clock.with_timeout
      (Time_float.Span.of_sec timeout_s)
      (Monitor.try_with connect_and_rpc)
  with
  | `Timeout -> Error (sprintf "Timed out waiting for daemon at %s" sock_path)
  | `Result (Error exn) -> Error (Exn.to_string exn)
  | `Result (Ok res) -> res
;;

let send_request_to_socket ~sock_path ?session ?timeout_s req =
  let json_str = Yojson.Safe.to_string (request_to_yojson ?session req) in
  send_raw_json ~sock_path ?timeout_s json_str
;;

let socket_reachable sock_path =
  if not (Stdlib.Sys.file_exists sock_path)
  then return false
  else (
    match%map
      Clock.with_timeout
        (Time_float.Span.of_ms 500.)
        (Monitor.try_with (fun () ->
           Tcp.with_connection (Tcp.Where_to_connect.of_file sock_path) (fun _ _ _ ->
             return ())))
    with
    | `Result (Ok ()) -> true
    | _ -> false)
;;

let wait_for_socket ~sock_path ~timeout_ms =
  let deadline =
    Time_float.add (Time_float.now ()) (Time_float.Span.of_ms (Float.of_int timeout_ms))
  in
  let rec loop () =
    if%bind socket_reachable sock_path
    then return true
    else if Time_float.(Time_float.now () >= deadline)
    then return false
    else (
      let%bind () = Clock.after (Time_float.Span.of_ms 30.) in
      loop ())
  in
  loop ()
;;

let wait_lock_free ~lock_path ~timeout_ms =
  let deadline =
    Time_float.add (Time_float.now ()) (Time_float.Span.of_ms (Float.of_int timeout_ms))
  in
  let is_free () =
    if not (Stdlib.Sys.file_exists lock_path)
    then true
    else (
      try
        let fd =
          Core_unix.openfile lock_path ~mode:[ Core_unix.O_RDWR; Core_unix.O_CLOEXEC ] ~perm:0o600
        in
        let acquired =
          try Core_unix.flock fd Core_unix.Flock_command.lock_exclusive with
          | _ -> false
        in
        Core_unix.close fd;
        acquired
      with
      | _ -> true)
  in
  let rec loop () =
    if is_free ()
    then return true
    else if Time_float.(Time_float.now () >= deadline)
    then return false
    else (
      let%bind () = Clock.after (Time_float.Span.of_ms 30.) in
      loop ())
  in
  loop ()
;;

let spawn_detached_clean ~argv =
  ignore (Ixtty_pty.spawn_detached ~argv : int)
;;

let resolve_target_socket ~slug ~auto_start_session =
  match Sys.getenv "IXTTY_SOCKET" with
  | Some sock when not (String.is_empty sock) -> return (Ok sock)
  | _ ->
    let host_sock = Paths.host_socket_path () in
    if%bind socket_reachable host_sock
    then return (Ok host_sock)
    else (
      let sess_sock = Paths.session_socket_path ~slug in
      if%bind socket_reachable sess_sock
      then return (Ok sess_sock)
      else if not auto_start_session
      then
        return
          (Error
             (Envelope.failure
                ~domain:Error_domain.Target
                ~code:"NO_DAEMON"
                ~message:(sprintf "No running daemon found for session '%s'" slug)
                ~next:(sprintf "Open a session with `ixtty open --session %s -- <command>` or start `ixtty serve`." slug)
                ()))
      else (
        let self_exe = Stdlib.Sys.executable_name in
        spawn_detached_clean ~argv:[ self_exe; "_session-daemon"; "--session"; slug ];
        if%bind wait_for_socket ~sock_path:sess_sock ~timeout_ms:5000
        then return (Ok sess_sock)
        else
          return
            (Error
               (Envelope.failure
                  ~domain:Error_domain.Environment
                  ~code:"DAEMON_START_TIMEOUT"
                  ~message:
                    (sprintf "Timed out waiting for local session daemon at %s" sess_sock)
                  ~next:
                    "If running inside a sandbox (such as srt), ask the user to start `ixtty \
                     serve` outside the sandbox and retry."
                  ()))))
;;

let probe_socket sock_path =
  if not (Stdlib.Sys.file_exists sock_path)
  then return `Missing
  else (
    match%map
      Clock.with_timeout
        (Time_float.Span.of_ms 500.)
        (Monitor.try_with (fun () ->
           Tcp.with_connection (Tcp.Where_to_connect.of_file sock_path) (fun _ _ _ ->
             return ())))
    with
    | `Result (Ok ()) -> `Reachable
    | `Result (Error exn) ->
      let msg = Exn.to_string exn in
      if String.is_substring msg ~substring:"Operation not permitted"
         || String.is_substring msg ~substring:"Permission denied"
      then `Denied msg
      else `Unreachable msg
    | `Timeout -> `Unreachable "timeout")
;;

let resolve_admin_socket ~slug =
  match Sys.getenv "IXTTY_ADMIN_SOCKET" with
  | Some sock when not (String.is_empty sock) -> return (Ok sock)
  | _ ->
    let admin_sock = Paths.admin_socket_path () in
    (match%bind probe_socket admin_sock with
     | `Reachable -> return (Ok admin_sock)
     | `Denied _ ->
       return
         (Error
            (Envelope.failure
               ~domain:Error_domain.Environment
               ~code:"UNSANDBOXED_REQUIRES_HOST"
               ~message:
                 "Unsandboxed ixtty sessions cannot be opened from inside the sandbox (admin \
                  control socket denied)."
               ~next:
                 "Request explicit host-approved unsandboxed execution outside the sandbox (for \
                  example, `shell_command` with `no_sandbox=true` in ellama) and re-run `ixtty \
                  open --unsandboxed`."
               ()))
     | `Missing | `Unreachable _ ->
       let host_sock = Paths.host_socket_path () in
       if%bind socket_reachable host_sock
       then
         return
           (Error
              (Envelope.failure
                 ~domain:Error_domain.Environment
                 ~code:"UNSANDBOXED_REQUIRES_HOST"
                 ~message:
                   "Host daemon is running, but its admin control socket is unavailable (either \
                    running inside a sandbox or host daemon started with --forbid-unsandboxed)."
                 ~next:
                   "Ensure `ixtty serve` is running without `--forbid-unsandboxed`, and run \
                    `ixtty open --unsandboxed` on the host outside the sandbox."
                 ()))
       else resolve_target_socket ~slug ~auto_start_session:true)
;;

let attach_client ~slug =
  let%bind target = resolve_target_socket ~slug ~auto_start_session:false in
  match target with
  | Error env_fail ->
    print_endline (Envelope.to_json_string env_fail);
    return 1
  | Ok sock_path ->
    let stdin_fd = Core_unix.stdin in
    let is_tty = Core_unix.isatty stdin_fd in
    let rows, cols = if is_tty then Ixtty_pty.Tty.get_winsize stdin_fd else 24, 80 in
    let req =
      `Assoc
        [ "version", `String protocol_version
        ; "op", `String "attach"
        ; "session", `String slug
        ; "rows", `Int rows
        ; "cols", `Int cols
        ]
    in
    let where = Tcp.Where_to_connect.of_file sock_path in
    Tcp.with_connection where (fun _sock reader writer ->
      Writer.write_line writer (Yojson.Safe.to_string req);
      let%bind () = Writer.flushed writer in
      match%bind Reader.read_line reader with
      | `Eof ->
        print_endline
          (Envelope.to_json_string
             (Envelope.failure
                ~domain:Error_domain.Protocol
                ~code:"ATTACH_FAILED"
                ~message:"Daemon closed connection during attach"
                ()));
        return 1
      | `Ok line ->
        let ok =
          try
            match Yojson.Safe.from_string line with
            | `Assoc fields ->
              (match List.Assoc.find fields "ok" ~equal:String.equal with
               | Some (`Bool true) -> true
               | _ -> false)
            | _ -> false
          with
          | _ -> false
        in
        if not ok
        then (
          print_endline line;
          return 1)
        else (
          let saved_tty = if is_tty then Some (Ixtty_pty.Tty.enter_raw stdin_fd) else None in
          let cleanup () =
            Option.iter saved_tty ~f:(fun s -> Ixtty_pty.Tty.restore stdin_fd s)
          in
          let detach_ivar = Ivar.create () in
          let stdout_w = Lazy.force Writer.stdout in
          let stdin_r = Lazy.force Reader.stdin in
          let pump_from_daemon () =
            let buf = Bytes.create 4096 in
            let rec loop () =
              match%bind Reader.read reader buf with
              | `Eof ->
                Ivar.fill_if_empty detach_ivar `Session_ended;
                return ()
              | `Ok n ->
                Writer.write stdout_w (Bytes.To_string.sub buf ~pos:0 ~len:n);
                let%bind () = Writer.flushed stdout_w in
                loop ()
            in
            loop ()
          in
          let pump_from_stdin () =
            let buf = Bytes.create 1024 in
            let rec loop () =
              match%bind Reader.read stdin_r buf with
              | `Eof ->
                (* Non-TTY stdin EOF (e.g. piped input): stop sending input but
                   keep draining daemon output until the session exits. *)
                return ()
              | `Ok n ->
                let chunk = Bytes.To_string.sub buf ~pos:0 ~len:n in
                (* Ctrl+] is ASCII 0x1d (29) -> detach cleanly *)
                (match String.index chunk '\x1d' with
                 | Some idx ->
                   if idx > 0
                   then (
                     Writer.write writer (String.prefix chunk idx);
                     let%bind () = Writer.flushed writer in
                     Ivar.fill_if_empty detach_ivar `User_detach;
                     return ())
                   else (
                     Ivar.fill_if_empty detach_ivar `User_detach;
                     return ())
                 | None ->
                   Writer.write writer chunk;
                   let%bind () = Writer.flushed writer in
                   loop ())
            in
            loop ()
          in
          don't_wait_for (pump_from_daemon ());
          don't_wait_for (pump_from_stdin ());
          let%bind reason = Ivar.read detach_ivar in
          cleanup ();
          (match reason with
           | `User_detach ->
             printf "\r\n[ixtty: detached from session '%s']\r\n%!" slug
           | `Session_ended ->
             printf "\r\n[ixtty: session '%s' ended]\r\n%!" slug);
          return 0))
;;
