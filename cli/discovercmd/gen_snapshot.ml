let () =
  match Array.to_list Sys.argv with
  | _ :: "--examples-digest" :: rest ->
    print_string (Fennec_discover_core.Snapshot_gen.examples_digest ~root:(match rest with r :: _ -> r | [] -> "."))
  | _ :: "--embed" :: blob :: _ ->
    Fennec_discover_core.Snapshot_gen.emit_embedded (In_channel.with_open_bin blob In_channel.input_all)
  | _ :: "--hunt-docs" :: file :: _ -> Fennec_discover_core.Hunt_docs.write ~dir:(Filename.dirname file) stdout
  | args ->
  let build =
    match args with
    | [ _; root; hunt; paw; fur; burrow ] ->
      let dir = Filename.dirname in
      fun () ->
        Fennec_discover_core.Hunt_docs.unfolded (In_channel.with_open_bin hunt In_channel.input_all) @@ fun hunt ->
        Fennec_discover_core.Snapshot_gen.build ~root ~hunt ~paw:(dir paw) ~fur:(dir fur) ~burrow:(dir burrow)
    | _ -> prerr_endline "usage: gen_snapshot ROOT HUNT.DOCS, and a file in the folder of each: paw, fur, burrow, as they are installed"; exit 2
  in
  match build () with
  | snapshot ->
    let open Fennec_discover_core in
    (* the texts a query would otherwise tokenize: evidence windows, labels and paths, docs, signatures *)
    let long t = String.length t >= 16 in
    let seen = Normalize.Cache.create 65536 in
    let bags = ref [] in
    let add t =
      if long t && not (Normalize.Cache.mem seen t) then begin
        Normalize.Cache.add seen t ();
        bags := (t, Normalize.joined_words (Normalize.words_uncached t)) :: !bags
      end
    in
    List.iter (fun (e : Discover_model.evidence) -> add e.text; add e.label; add e.source.path) snapshot.Discover_model.evidence;
    List.iter
      (fun (i : Discover_model.public_item) ->
        Option.iter add i.doc; add (Retrieve.own_doc i); add i.path; Option.iter add i.signature)
      snapshot.public_items;
    set_binary_mode_out stdout true;
    print_string (Snapshot_codec.pack snapshot (Array.of_list (List.rev !bags)))
  | exception Fennec_discover_core.Snapshot_gen.Undocumented_syntax missing ->
    prerr_endline
      "fennec discover: these ppx names are accepted but not documented. Give each a doc comment that leads\n\
       with the syntax as code — (** [let[@cron \"0 3 * * *\"] f () = …] runs f on a schedule … *) — on its\n\
       declaring binding, or floating at the top level when it is matched by hand:";
    List.iter (fun m -> prerr_endline ("  " ^ m)) missing;
    exit 1
