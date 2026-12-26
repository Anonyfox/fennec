(* The persistent write outbox (PWA tier 3): the codec for buffered method calls that must survive a
   page reload. An entry is exactly what re-issuing needs — (method name, wire params, seed) —
   because closures don't survive: the resolver is gone (fire-and-forget after a reload, like
   Meteor), and the stub re-runs via Method.stub_replay with the SAME seed, so the restored
   simulation mints identical ids. Pure, unit-tested natively; the browser client owns
   when to persist/restore. *)

type entry = { name : string; params : Bson.t list; seed : string option }

let encode (entries : entry list) : string =
  Fennec_ddp.Ejson.encode
    (Bson.Array
       (List.map
          (fun e ->
            Bson.Document
              (("n", Bson.String e.name) :: ("p", Bson.Array e.params)
              :: (match e.seed with Some s -> [ ("s", Bson.String s) ] | None -> [])))
          entries))

(* malformed / legacy payloads decode to [] (and malformed items are skipped) — never a crash *)
let decode (s : string) : entry list =
  match Fennec_ddp.Ejson.decode s with
  | Bson.Array items ->
      List.filter_map
        (function
          | Bson.Document kvs -> (
              match (List.assoc_opt "n" kvs, List.assoc_opt "p" kvs) with
              | Some (Bson.String name), Some (Bson.Array params) ->
                  let seed = match List.assoc_opt "s" kvs with Some (Bson.String x) -> Some x | _ -> None in
                  Some { name; params; seed }
              | _ -> None)
          | _ -> None)
        items
  | _ | (exception Fennec_ddp.Json.Parse_error _) -> []

let%test "outbox codec: round-trips entries (seed optional); malformed payloads decode to []" =
  let entries =
    [ { name = "addTask"; params = [ Bson.str "hi" ]; seed = Some "s1" };
      { name = "ping"; params = []; seed = None } ]
  in
  decode (encode entries) = entries && decode "garbage" = [] && decode "{}" = []
