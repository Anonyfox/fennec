(* See copies.mli. *)

(* what ocamldep says: all modules that a file names, whether they are the app's or not *)
let names ~is_interface file =
  let tool_name = "ocamldep" in
  Depend.free_structure_names := Misc.Stdlib.String.Set.empty;
  let nothing_bound = Misc.Stdlib.String.Map.empty in
  if is_interface then Depend.add_signature nothing_bound (Pparse.parse_interface ~tool_name file) else Depend.add_implementation nothing_bound (Pparse.parse_implementation ~tool_name file);
  String.concat " " ((file ^ ":") :: Misc.Stdlib.String.Set.elements !Depend.free_structure_names)

(* The caller wants these next, and a copy more for them would take longer than they do. It has them once the preprocessor has ended and written what it makes. *)
let names_too words =
  let rec made = function "-o" :: file :: _ -> Some file | _ :: rest -> made rest | [] -> None in
  match (Sys.getenv_opt "FENNEC_NAMES", made words) with
  | Some into, Some made ->
    let write () =
      let names = names ~is_interface:(List.mem "--intf" words) made in
      Out_channel.with_open_bin into (fun out -> output_string out (names ^ "\n"))
    in
    (* without the file they are asked for by themselves *)
    at_exit (fun () -> if Sys.file_exists made then try write () with _ -> (try Sys.remove into with Sys_error _ -> ()))
  | _ -> ()

(* nobody is told how it ended, so it is started as a program *)
let refuse () = Unix.kill (Unix.getpid ()) Sys.sigkill

let serve () =
  let at = !Arg.current in
  (* A copy ends before there is anything to collect. A collector that looks all the same writes into memory that is shared until then, and each page of it is copied. *)
  Gc.set { (Gc.get ()) with minor_heap_size = 4 * 1024 * 1024; space_overhead = 1000 };
  match Fur_copies.words () with
  | [ "ocamldep"; "-modules"; (("-impl" | "-intf") as kind); file ] ->
    print_endline (names ~is_interface:(kind = "-intf") file);
    exit 0
  | "ppx.exe" :: words when List.length words < Array.length Sys.argv - at -> names_too words; List.iteri (fun i word -> Sys.argv.(at + 1 + i) <- word) words
  | _ -> refuse ()

let () =
  Ppxlib.Driver.add_arg "-copies" (Arg.Unit serve) ~doc:" wait to be called, and answer each call with a copy";
  Ppxlib.Driver.add_arg "-nothing" (Arg.Unit ignore) ~doc:" room for a word of a call"
