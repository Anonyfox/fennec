(* Declared indexes on the embedded engine: what an index of columns has is added up without reading a document, and what it lacks is
   still answered. *)

let dir = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "fennec-indexes-burrow-%d" (Unix.getpid ()))
let () = Unix.putenv "MONGO_URL" ("burrow://" ^ dir)

module Pulse = Fennec_pulse_app

module Visit = struct
  type t = { id : string; source : string; ms : int; page : string } [@@deriving collection ~name:"visits"]

  let () = [%index columns (source, ms)]
end

module Source = struct
  type t = { source : string; [@key "_id"] visits : int; ms : int } [@@deriving model]
end

let check msg c = if c then Printf.printf "  ok: %s\n%!" msg else (Printf.printf "  FAIL: %s\n%!" msg; exit 1)
let visits = List.init 3_000 (fun i -> { Visit.id = ""; source = [| "friends"; "mail"; "search" |].(i mod 3); ms = i mod 97; page = String.make 300 (Char.chr (97 + (i mod 5))) })

(* the visits and their milliseconds by source, as the stages add them up and as OCaml does *)
let by_source asked =
  let sum of_ = Bson.(doc [ ("$sum", of_) ]) in
  Pulse.aggregate Visit.collection Source.codec
    Bson.[ doc [ ("$match", doc [ (asked, doc [ ("$gte", str "") ]) ]) ];
           doc [ ("$group", doc [ ("_id", str "$source"); ("visits", sum (int 1)); ("ms", sum (str "$ms")) ]) ]; doc [ ("$sort", doc [ ("_id", int 1) ]) ] ]

let expected =
  List.map
    (fun source ->
      let of_it = List.filter (fun (v : Visit.t) -> v.source = source) visits in
      { Source.source; visits = List.length of_it; ms = List.fold_left (fun all (v : Visit.t) -> all + v.ms) 0 of_it })
    [ "friends"; "mail"; "search" ]

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  Fennec_data.boot ~sw ~net:(Eio.Stdenv.net env) ();
  ignore (Pulse.insert_many Visit.collection visits);
  let read = ref [] in
  Burrow.Engine.on_scan := (fun name ~selector:_ -> read := name :: !read);
  check "what the columns have is added up" (by_source "source" = expected);
  check "and no document read for it" (!read = []);
  check "so is what they do not have" (by_source "page" = expected);
  check "out of the documents" (!read = [ "visits" ]);
  print_endline "declared indexes on burrow: all checks passed"
