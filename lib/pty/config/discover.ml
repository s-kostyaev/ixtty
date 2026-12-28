module C = Configurator.V1

let () =
  C.main ~name:"ixtty_pty" (fun c ->
    let libs =
      match C.ocaml_config_var c "system" with
      | Some s when String.length s >= 5 && String.sub s 0 5 = "linux" ->
        [ "-lutil" ]
      | _ -> []
    in
    C.Flags.write_sexp "c_library_flags.sexp" libs)
