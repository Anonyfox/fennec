(* What a developer reads on stderr, so it stands here: the library itself knows no file descriptors. *)

module MS = Fennec_pulse_live.Merge_store
module Live = Fennec_pulse_live.Live
module B = Bson

(* a publication with [~fields] sends a part of each document: whoever reads, sorts or filters by more is told *)
let%test "a component that asks for what is not sent is told which field, once" =
  let told f =
    let read, write = Unix.pipe () and stderr = Unix.dup Unix.stderr in
    flush Stdlib.stderr; Unix.dup2 write Unix.stderr; Unix.close write;
    Fun.protect f ~finally:(fun () -> flush Stdlib.stderr; Unix.dup2 stderr Unix.stderr; Unix.close stderr);
    let text = In_channel.input_all (Unix.in_channel_of_descr read) in
    List.filter (( <> ) "") (String.split_on_char '\n' text)
  in
  let codec =
    Sift.(seal (record (fun id name score note -> (id, name, score, note))
      |> field doc_id (fun (id, _, _, _) -> id) |> field (req "name" string) (fun (_, n, _, _) -> n)
      |> field (req "score" float) (fun (_, _, s, _) -> s) |> field (opt "note" string) (fun (_, _, _, n) -> n)))
  in
  let dens = Def.v "part_t" codec and name = Sift.req "name" Sift.string and score = Sift.req "score" Sift.float and note = Sift.req "note" Sift.string in
  let names = Projection.v ~fields:[ ("name", B.int 1) ] ~decode:(fun d -> Sift.field_get name d) in
  let cache () =
    let t = Live.create () in
    List.iter (fun id -> MS.added (Live.store t) ~sub:"a" ~collection:"part_t" ~id ~fields:[ ("name", B.str id) ]) [ "x"; "y" ];
    t
  in
  let says read words = match told read with [ line ] -> List.for_all (Hunt_unit.contains line) words | _ -> false in
  let by_score t () = ignore (Live.find_p t dens names ~where:[ Filter.gt score 1. ] ~sort:Sort.(by [ desc score; asc name ]) ()) in
  let t = cache () in
  says (by_score t) [ "part_t"; "score"; "~fields" ]
  && told (by_score t) = []
  && told (fun () -> ignore (Live.find_p (cache ()) dens names ~where:[ Filter.eq note "a" ] ~sort:Sort.(by [ asc name ]) ())) = []
  && (match told (fun () -> ignore (Live.find_c (cache ()) dens ())) with [ a; _ ] -> Hunt_unit.contains a "score" && Hunt_unit.contains a "~fields" | _ -> false)

let () = exit (Hunt_unit.run ())
