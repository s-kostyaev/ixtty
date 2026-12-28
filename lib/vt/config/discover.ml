module C = Configurator.V1

let homebrew_prefixes =
  [ "/opt/homebrew/opt/libvterm"
  ; "/usr/local/opt/libvterm"
  ; "/opt/homebrew"
  ; "/usr/local"
  ]

let static_requested () =
  match Sys.getenv_opt "IXTTY_STATIC_VTERM" with
  | Some ("1" | "true" | "TRUE" | "yes" | "YES") -> true
  | _ -> false

let find_static_archive cflags libs =
  let dirs_from_libs =
    List.filter_map
      (fun flag ->
        if String.length flag > 2 && String.sub flag 0 2 = "-L"
        then Some (String.sub flag 2 (String.length flag - 2))
        else None)
      libs
  in
  let dirs_from_cflags =
    List.filter_map
      (fun flag ->
        if String.length flag > 2 && String.sub flag 0 2 = "-I"
        then (
          let inc = String.sub flag 2 (String.length flag - 2) in
          Some (Filename.concat (Filename.dirname inc) "lib"))
        else None)
      cflags
  in
  let standard_dirs =
    [ "/opt/homebrew/opt/libvterm/lib"
    ; "/usr/local/opt/libvterm/lib"
    ; "/usr/lib/x86_64-linux-gnu"
    ; "/usr/lib/aarch64-linux-gnu"
    ; "/usr/lib64"
    ; "/usr/lib"
    ]
  in
  let candidates = dirs_from_libs @ dirs_from_cflags @ standard_dirs in
  List.find_map
    (fun dir ->
      let archive = Filename.concat dir "libvterm.a" in
      if Sys.file_exists archive then Some archive else None)
    candidates

let probe_prefix prefix =
  let inc = Filename.concat prefix "include" in
  let lib = Filename.concat prefix "lib" in
  let header = Filename.concat inc "vterm.h" in
  let dylib = Filename.concat lib "libvterm.dylib" in
  let static_lib = Filename.concat lib "libvterm.a" in
  let so = Filename.concat lib "libvterm.so" in
  if Sys.file_exists header
     && (Sys.file_exists dylib || Sys.file_exists static_lib || Sys.file_exists so)
  then Some ({ C.Pkg_config.cflags = [ "-I" ^ inc ]; libs = [ "-L" ^ lib; "-lvterm" ] })
  else None

let () =
  C.main ~name:"ixtty_vt" (fun c ->
    let default : C.Pkg_config.package_conf =
      { cflags = []; libs = [ "-lvterm" ] }
    in
    let from_env_prefix =
      match Sys.getenv_opt "IXTTY_VTERM_PREFIX" with
      | Some p when p <> "" -> probe_prefix p
      | _ -> None
    in
    let from_pkg_config =
      match from_env_prefix with
      | Some _ -> None
      | None ->
        (match C.Pkg_config.get c with
         | None -> None
         | Some pc -> C.Pkg_config.query pc ~package:"vterm")
    in
    let conf =
      match from_env_prefix with
      | Some conf -> conf
      | None ->
        (match from_pkg_config with
         | Some conf -> conf
         | None ->
           (match List.find_map probe_prefix homebrew_prefixes with
            | Some conf -> conf
            | None -> default))
    in
    let libs =
      if static_requested ()
      then (
        match find_static_archive conf.cflags conf.libs with
        | Some archive -> [ archive ]
        | None ->
          C.die "IXTTY_STATIC_VTERM=1 requested, but libvterm.a was not found")
      else conf.libs
    in
    C.Flags.write_sexp "c_flags.sexp" conf.cflags;
    C.Flags.write_sexp "c_library_flags.sexp" libs)
