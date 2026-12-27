(* See artifact.mli. *)

(* Each build writes a new file, and macOS looks at a new program when it is started for the first time: 0.28 s instead of 0.10 s
   until a server is bound, and many seconds while the machine is busy. The interpreter stays the same one.
   Only the first two bytes are read unless they are "#!", so a native program is not searched for the end of a line. *)
let command_of path =
  let direct = (path, [| path |]) in
  match
    In_channel.with_open_bin path (fun ic ->
        if In_channel.really_input_string ic 2 = Some "#!" then In_channel.input_line ic else None)
  with
  | Some line -> (
    match List.filter (( <> ) "") (String.split_on_char ' ' (String.trim line)) with
    | interp :: args when Sys.file_exists interp -> (interp, Array.of_list ((interp :: args) @ [ path ]))
    | _ -> direct)
  | None -> direct
  | exception Sys_error _ -> direct

let%test "bytecode is started through its interpreter, anything else as it is" =
  let script = Filename.temp_file "fennec-srv" ".bc" and plain = Filename.temp_file "fennec-srv" ".exe" in
  Out_channel.with_open_bin script (fun oc -> output_string oc "#!/bin/sh\nexit 0\n");
  Out_channel.with_open_bin plain (fun oc -> output_string oc "\xcf\xfa\xed\xfe not a script");
  let ok =
    command_of script = ("/bin/sh", [| "/bin/sh"; script |])
    && command_of plain = (plain, [| plain |])
    && command_of "/nonexistent/server.bc" = ("/nonexistent/server.bc", [| "/nonexistent/server.bc" |])
  in
  Sys.remove script; Sys.remove plain;
  ok
