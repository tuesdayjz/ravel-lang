let () =
  (* Turn Ctrl-C into [Sys.Break] so a long reduction can be stopped with a
     clean diagnostic instead of a raw signal termination. *)
  Sys.catch_break true;
  try Cli.main () with
  | (Ravel_error.Parse_error _ | Ravel_error.Compile_error _
     | Ravel_error.Runtime_error _) as exn ->
      (* Errors raised before the input source was read (e.g. while parsing
         argv) are reported without a source excerpt by [Ravel_error.report]. *)
      Ravel_error.report exn
  | Sys_error message ->
      prerr_endline ("I/O error: " ^ message);
      exit 1
  | Sys.Break ->
      prerr_endline "Interrupted.";
      exit 130
  | Failure message ->
      prerr_endline ("Runtime failure: " ^ message);
      exit 1
