open! Core

type exit_status =
  | Exited of int
  | Signaled of int
[@@deriving sexp, compare, equal]

type t =
  { master_fd : Core_unix.File_descr.t
  ; pid : int
  ; mutable closed : bool
  }

external raw_spawn
  :  string array
  -> (string * string) array
  -> string option
  -> int
  -> int
  -> int * int
  = "ixtty_pty_spawn"

external raw_set_winsize : int -> int -> int -> unit = "ixtty_pty_set_winsize"
external raw_killpg : int -> int -> unit = "ixtty_pty_killpg"
external raw_waitpid_nohang : int -> (bool * int) option = "ixtty_pty_waitpid_nohang"
external raw_tty_enter : int -> string = "ixtty_tty_raw_enter"
external raw_tty_restore : int -> string -> unit = "ixtty_tty_restore"
external raw_tty_get_winsize : int -> int * int = "ixtty_tty_get_winsize"
external raw_spawn_detached : string array -> int = "ixtty_spawn_detached"

let spawn_detached ~argv = raw_spawn_detached (Array.of_list argv)

let spawn ~argv ?(env = []) ?cwd ~rows ~cols () =
  let master_int, pid =
    raw_spawn (Array.of_list argv) (Array.of_list env) cwd rows cols
  in
  let master_fd = Core_unix.File_descr.of_int master_int in
  { master_fd; pid; closed = false }
;;

let master_fd t = t.master_fd
let pid t = t.pid

let set_winsize t ~rows ~cols =
  if not t.closed
  then raw_set_winsize (Core_unix.File_descr.to_int t.master_fd) rows cols
;;

let signal_tag = function
  | `INT -> 0
  | `TERM -> 1
  | `KILL -> 2
  | `HUP -> 3
  | `STOP -> 4
  | `CONT -> 5
  | `WINCH -> 6
;;

let killpg t ~signal = raw_killpg t.pid (signal_tag signal)

let waitpid_nohang t =
  match raw_waitpid_nohang t.pid with
  | None -> None
  | Some (false, code) -> Some (Exited code)
  | Some (true, sig_num) -> Some (Signaled sig_num)
;;

let write_all t data =
  if t.closed || String.is_empty data
  then Ok ()
  else (
    let len = String.length data in
    let bytes = Bytes.of_string data in
    let rec loop pos retries =
      if pos >= len
      then Ok ()
      else (
        try
          let n = Core_unix.single_write t.master_fd ~buf:bytes ~pos ~len:(len - pos) in
          if n <= 0 then Error "Short write to PTY master" else loop (pos + n) 0
        with
        | Core_unix.Unix_error ((EAGAIN | EWOULDBLOCK | EINTR), _, _) ->
          if retries > 200
          then Error "Timed out writing to PTY master"
          else (
            ignore (Core_unix.nanosleep 0.002 : float);
            loop pos (retries + 1))
        | Core_unix.Unix_error (err, _, _) ->
          Error (sprintf "PTY write error: %s" (Core_unix.Error.message err)))
    in
    loop 0 0)
;;

let close_master t =
  if not t.closed
  then (
    t.closed <- true;
    try Core_unix.close t.master_fd with _ -> ())
;;

module Tty = struct
  type saved = string

  let enter_raw fd = raw_tty_enter (Core_unix.File_descr.to_int fd)
  let restore fd saved = raw_tty_restore (Core_unix.File_descr.to_int fd) saved
  let get_winsize fd = raw_tty_get_winsize (Core_unix.File_descr.to_int fd)
end
