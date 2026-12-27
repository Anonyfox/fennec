(* See copies.mli. *)

(* what ocamldep says: all modules that a file names, whether they are the app's or not *)
let names ~is_interface file =
  let tool_name = "ocamldep" in
  Depend.free_structure_names := Misc.Stdlib.String.Set.empty;
  let nothing_bound = Misc.Stdlib.String.Map.empty in
  if is_interface then Depend.add_signature nothing_bound (Pparse.parse_interface ~tool_name file) else Depend.add_implementation nothing_bound (Pparse.parse_implementation ~tool_name file);
  String.concat " " ((file ^ ":") :: Misc.Stdlib.String.Set.elements !Depend.free_structure_names)

(* nobody is told how it ended, so it is started as a program *)
let refuse () = Unix.kill (Unix.getpid ()) Sys.sigkill

let serve () =
  let at = !Arg.current in
  match Fur_copies.words () with
  | [ "ocamldep"; "-modules"; (("-impl" | "-intf") as kind); file ] ->
    print_endline (names ~is_interface:(kind = "-intf") file);
    exit 0
  | "ppx.exe" :: words when List.length words < Array.length Sys.argv - at -> List.iteri (fun i word -> Sys.argv.(at + 1 + i) <- word) words
  | _ -> refuse ()

let () =
  Ppxlib.Driver.add_arg "-copies" (Arg.Unit serve) ~doc:" wait to be called, and answer each call with a copy";
  Ppxlib.Driver.add_arg "-nothing" (Arg.Unit ignore) ~doc:" room for a word of a call"
