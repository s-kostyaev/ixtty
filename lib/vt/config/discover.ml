module C = Configurator.V1

let homebrew_prefixes =
  [ "/opt/homebrew/opt/libvterm"
  ; "/usr/local/opt/libvterm"
  ; "/opt/homebrew"
  ; "/usr/local"
  ]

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
    let from_pkg_config =
      match C.Pkg_config.get c with
      | None -> None
      | Some pc -> C.Pkg_config.query pc ~package:"vterm"
    in
    let conf =
      match from_pkg_config with
      | Some conf -> conf
      | None ->
        (match List.find_map probe_prefix homebrew_prefixes with
         | Some conf -> conf
         | None -> default)
    in
    C.Flags.write_sexp "c_flags.sexp" conf.cflags;
    C.Flags.write_sexp "c_library_flags.sexp" conf.libs)
