module C = Configurator.V1

let () =
  C.main ~name:"bimage_display" (fun c ->
      let system = C.ocaml_config_var_exn c "system" in
      let c_flags, link_flags =
        match system with
        | "macosx" ->
            (* Include both Apple Silicon (/opt/homebrew) and Intel (/usr/local) paths *)
            ( [ "-I/opt/homebrew/include"; "-I/usr/local/include" ],
              [
                "-L/opt/homebrew/lib";
                "-L/usr/local/lib";
                "-framework";
                "OpenGL";
                "-lGLEW";
              ] )
        | _ ->
            (* Linux / standard Unix defaults *)
            ( [ "-I/usr/local/include" ],
              [ "-L/usr/local/lib"; "-lGL"; "-lGLEW" ] )
      in
      C.Flags.write_sexp "c_flags.sexp" c_flags;
      C.Flags.write_sexp "c_library_flags.sexp" link_flags)
