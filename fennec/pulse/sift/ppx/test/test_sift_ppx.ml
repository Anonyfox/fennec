(* Proves [@@deriving model] works through the standalone sift.ppx driver, linking ONLY
   fennec.pulse.sift — NO collection, NO Mongo, NO fur. A plain record → a working codec + Fields. *)

(* enums: a constant-constructor variant derives a string codec — in scope as [x_codec], or as
   [M.codec] (+ an empty [M.Fields]) inside a module *)
type status = Open | In_progress | ReviewNeeded | Closed [@name "done"] [@@deriving model]

module Priority = struct
  type t = Low | High [@@deriving model]
end

(* another module's named enum, used qualified ([Shelf.zone] → [Shelf.zone_codec]) — the way a form
   model reuses a collection's closed set *)
module Shelf = struct
  type zone = Front | Back_room [@name "back-room"] [@@deriving model]
end

type t = {
  id : string;
  title : string;
  tags : string list;
  note : string option;
  status : status;
  priority : Priority.t;
  history : status list;
  zone : Shelf.zone;
}
[@@deriving model]

let () =
  let v =
    { id = "507f1f77bcf86cd799439011"; title = "hi"; tags = [ "a"; "b" ]; note = Some "n"; status = In_progress;
      priority = Priority.High; history = [ Open; ReviewNeeded; Closed ]; zone = Shelf.Back_room }
  in
  let has s sub =
    let n = String.length sub in
    let rec go i = i + n <= String.length s && (String.sub s i n = sub || go (i + 1)) in
    go 0
  in
  let ok =
    (* the generated codec round-trips through BSON and native JSON *)
    (match Sift.decode codec (Sift.to_bson codec v) with Ok v' -> Sift.equal codec v v' | _ -> false)
    && (match Sift.decode_json codec (Sift.encode_json codec v) with Ok v' -> Sift.equal codec v v' | _ -> false)
    (* the generated Fields handles carry the wire name + requiredness *)
    && String.equal (Sift.field_name Fields.title) "title"
    && Sift.field_required Fields.id (* a field named id ⇒ doc_id (required) *)
    && not (Sift.field_required Fields.note) (* an option field ⇒ opt (not required) *)
    (* enums: snake_case wire names, [@name] overrides, lists of enums, a module enum *)
    && (let j = Sift.encode_json codec v in
        has j {|"status":"in_progress"|} && has j {|"priority":"high"|} && has j {|"zone":"back-room"|}
        && has j {|"history":["open","review_needed","done"]|})
    && (match Sift.decode_json status_codec {|"done"|} with Ok Closed -> true | _ -> false)
    && (match Sift.decode_json codec {|{"_id":"507f1f77bcf86cd799439011","title":"x","tags":[],"status":"archived","priority":"low","history":[],"zone":"front"}|} with
        | Error [ e ] -> e.Sift.path = [ "status" ] && e.Sift.code = "one_of"
        | _ -> false)
  in
  if ok then print_endline "deriving model: standalone codec + Fields OK"
  else (
    prerr_endline "deriving model: FAILED";
    exit 1)
