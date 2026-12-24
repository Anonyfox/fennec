(* See artifact.mli. *)

(* the OCaml EXECUTABLE bytecode trailer is "Caml1999X<nnn>"; the 'X' is the exec discriminant.
   Checking it (not just "Caml1999") rejects a .cmo/.cma ("Caml1999O"/"Caml1999A"/…) should [path]
   ever point at the wrong artifact, as well as a half-written file lacking the trailer. *)
let magic_prefix = "Caml1999X"

let bytecode_ready path =
  match (try Some (open_in_bin path) with _ -> None) with
  | None -> false
  | Some ic ->
    Fun.protect
      ~finally:(fun () -> close_in_noerr ic)
      (fun () ->
        let len = in_channel_length ic in
        len >= 12
        &&
        (seek_in ic (len - 12);
         let s = really_input_string ic 12 in
         String.length s = 12 && String.sub s 0 (String.length magic_prefix) = magic_prefix))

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

(* ──── tests ──── *)

let write_ path contents = let oc = open_out_bin path in output_string oc contents; close_out oc

let%test "complete bytecode (magic trailer present) -> true [budget 1000ms: a file on disk]" =
  let tmp = Filename.temp_file "fennec_artifact" ".bc" in
  write_ tmp (String.make 100 'x' ^ "Caml1999X036");
  let r = bytecode_ready tmp in Sys.remove tmp; r

let%test "no magic trailer -> false" =
  let tmp = Filename.temp_file "fennec_artifact" ".bc" in
  write_ tmp (String.make 100 'x');
  let r = bytecode_ready tmp in Sys.remove tmp; not r

let%test "too short -> false" =
  let tmp = Filename.temp_file "fennec_artifact" ".bc" in
  write_ tmp "short";
  let r = bytecode_ready tmp in Sys.remove tmp; not r

let%test "non-exec magic (.cmo) -> false" =
  let tmp = Filename.temp_file "fennec_artifact" ".bc" in
  write_ tmp (String.make 100 'x' ^ "Caml1999O008");
  let r = bytecode_ready tmp in Sys.remove tmp; not r

let%test "missing file -> false" =
  not (bytecode_ready "/no/such/file.bc")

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
