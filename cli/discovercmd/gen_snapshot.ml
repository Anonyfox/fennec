let () =
  match Array.to_list Sys.argv with
  | _ :: "--examples-digest" :: rest ->
    print_string (Fennec_discover_core.Snapshot_gen.examples_digest ~root:(match rest with r :: _ -> r | [] -> "."))
  | args ->
  let root = match args with _ :: root :: _ -> root | _ -> "." in
  match Fennec_discover_core.Snapshot_gen.build ~root with
  | snapshot -> Fennec_discover_core.Snapshot_gen.emit_ocaml snapshot
  | exception Fennec_discover_core.Snapshot_gen.Undocumented_syntax missing ->
    prerr_endline
      "fennec discover: these ppx names are accepted but not documented. Give each a doc comment that leads\n\
       with the syntax as code — (** [let[@cron \"0 3 * * *\"] f () = …] runs f on a schedule … *) — on its\n\
       declaring binding, or floating at the top level when it is matched by hand:";
    List.iter (fun m -> prerr_endline ("  " ^ m)) missing;
    exit 1
