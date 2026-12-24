(* Proves [@@deriving model] works through the standalone sift.ppx driver, linking ONLY
   fennec.pulse.sift — NO collection, NO Mongo, NO fur. A plain record → a working codec + Fields. *)

(* enums: a constant-constructor variant derives a string codec — in scope as [x_codec], or as
   [M.codec] (+ an empty [M.Fields]) inside a module *)
type status = Open | In_progress | ReviewNeeded [@label "Needs review"] | Closed [@name "done"] [@@deriving model]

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
  let module Later = struct
    (* what was added to a model that has documents already, and an id that is no _id *)
    type t = { id : string; [@key "id"] rank : int; [@default 1] marks : string list; [@default [ "new" ]] } [@@deriving model]
  end in
  let ok =
    ok
    && Sift.decode_json Later.codec {|{"id":"r1"}|} = Ok { Later.id = "r1"; rank = 1; marks = [ "new" ] }
    && Sift.encode_json Later.codec { Later.id = "r1"; rank = 2; marks = [] } = {|{"id":"r1","rank":2,"marks":[]}|}
    && Sift.default Later.codec = { Later.id = ""; rank = 1; marks = [ "new" ] }
  in
  if ok then print_endline "deriving model: standalone codec + Fields OK"
  else (
    prerr_endline "deriving model: FAILED";
    exit 1)

(* a validation attribute carries the app's own words: they are the error's [msg] (the [code] stays
   the machine one, for an i18n catalog); without one, the default wording *)
module Worded = struct
  type t = {
    name : string; [@trim] [@non_empty "Give the pack a name"] [@max_len (12, "Keep it under 12")]
    plan : string; [@one_of ([ "free"; "pro" ], "Pick Free or Pro")]
    seats : int; [@min (1, "A pack needs a seat")]
    email : string; [@email]
  }
  [@@deriving model]
end

let () =
  let errs json = match Sift.decode_json Worded.codec json with Error es -> List.map (fun (e : Sift.error) -> (e.code, e.msg)) es | Ok _ -> [] in
  let got = errs {|{"name":"   ","plan":"gold","seats":0,"email":"nope"}|} in
  let long = errs {|{"name":"Sandstone Crew Deluxe","plan":"pro","seats":3,"email":"a@b.co"}|} in
  let ok =
    List.mem ("min_len", "Give the pack a name") got
    && List.mem ("one_of", "Pick Free or Pro") got
    && List.mem ("min", "A pack needs a seat") got
    && List.mem ("pattern", "must be a valid email address") got   (* no message given: the default *)
    && long = [ ("max_len", "Keep it under 12") ]
  in
  if ok then print_endline "deriving model: attribute messages OK"
  else (
    List.iter (fun (c, m) -> prerr_endline (c ^ ": " ^ m)) (got @ long);
    prerr_endline "deriving model: attribute messages FAILED";
    exit 1)

(* a list field: [@min_items] / [@max_items] / [@unique_items] bound the list, the other attributes
   check each item *)
module Card = struct
  type t = {
    facts : string list; [@trim] [@max_len 5] [@min_items (1, "Enter at least one fact")] [@max_items 2]
    tags : string list; [@unique_items]
  }
  [@@deriving model]
end

let () =
  let errs json = match Sift.decode_json Card.codec json with Error es -> List.map (fun (e : Sift.error) -> (e.code, e.msg)) es | Ok _ -> [] in
  let ok =
    errs {|{"facts":["one"],"tags":["a","b"]}|} = []
    && List.mem ("min_items", "Enter at least one fact") (errs {|{"facts":[],"tags":[]}|})
    && List.mem ("min_items", "Enter at least one fact") (errs {|{"tags":[]}|}) (* absent = [] = too few *)
    && List.map fst (errs {|{"facts":["a","b","c"],"tags":[]}|}) = [ "max_items" ]
    && List.map fst (errs {|{"facts":["toolong"],"tags":[]}|}) = [ "max_len" ] (* per item *)
    && List.map fst (errs {|{"facts":["a"],"tags":["x","x"]}|}) = [ "unique_items" ]
    && (match Sift.validate Card.codec { Card.facts = [ " a " ]; tags = [] } with Ok () -> true | Error _ -> false)
  in
  if ok then print_endline "deriving model: list bounds OK"
  else (
    List.iter (fun (c, m) -> prerr_endline (c ^ ": " ^ m)) (errs {|{"tags":[]}|});
    prerr_endline "deriving model: list bounds FAILED";
    exit 1)

(* lists in lists, and options in them; the rules are for what is innermost *)
module Board = struct
  type t = { cells : int list list; [@min 0] [@max 9] marks : string option list; moods : string list option [@max_len 5] }
  [@@deriving model]
end

let () =
  let board = { Board.cells = [ []; [ 1; 2 ] ]; marks = [ None; Some "x" ]; moods = Some [ "calm" ] } in
  let ok =
    Sift.encode_json Board.codec board = {|{"cells":[[],[1,2]],"marks":[null,"x"],"moods":["calm"]}|}
    && Sift.decode Board.codec (Sift.to_bson Board.codec board) = Ok board
    && (match Sift.encode_checked Board.codec { board with cells = [ [ 1 ]; [ 10 ] ]; moods = Some [ "restless" ] } with
       | Error errors -> List.map (fun (e : Sift.error) -> (String.concat "." e.path, e.code)) errors = [ ("cells.1.0", "max"); ("moods.0", "max_len") ]
       | Ok _ -> false)
  in
  if ok then print_endline "deriving model: lists in lists OK"
  else (prerr_endline "deriving model: lists in lists FAILED"; exit 1)

(* the enum's everyday surface: its cases (named by the English plural), wire-name slugs both ways,
   human labels *)
type category = Gear | Food [@@deriving model]
type box = Crate [@@deriving model]
type day = Dawn [@@deriving model]

let () =
  let ok =
    statuses = [ Open; In_progress; ReviewNeeded; Closed ]
    && List.map status_slug statuses = [ "open"; "in_progress"; "review_needed"; "done" ]
    && List.for_all (fun s -> status_of_slug (status_slug s) = Some s) statuses
    && status_of_slug "Closed" = None
    && List.map status_label statuses = [ "Open"; "In progress"; "Needs review"; "Closed" ]
    && Priority.all = [ Priority.Low; Priority.High ] && Priority.slug Priority.High = "high"
    && Priority.of_slug "low" = Some Priority.Low && Priority.label Priority.Low = "Low"
    && Shelf.zones = [ Shelf.Front; Shelf.Back_room ] && Shelf.zone_of_slug "back-room" = Some Shelf.Back_room
    && categories = [ Gear; Food ] && boxes = [ Crate ] && days = [ Dawn ]
  in
  if ok then print_endline "deriving model: enum surface OK"
  else (prerr_endline "deriving model: enum surface FAILED"; exit 1)
