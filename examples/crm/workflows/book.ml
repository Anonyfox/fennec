(* The book's writes — dens, deals, notes, and the manager's bulk reassign. Every one starts by asking
   access.ml (a rep acts on their own patch, a manager on any, a viewer on nothing) and returns what the
   timeline needs to tell it (timeline.ml reacts to them [@after] they commit). *)

module Pulse = Fennec_pulse_app

(* a value the book won't take: which field, and why, in words — a form shows it at that field, a method
   answers it as the refusal's reason *)
exception Invalid of string * string

let now () = Pulse.Schedule.now ()

(* Sift says what's wrong with a value, field by field — the first violation, at its field, in words *)
let checked codec v =
  match Sift.validate codec v with
  | Ok () | Error [] -> v
  | Error (e :: _) -> raise (Invalid ((match e.Sift.path with f :: _ -> f | [] -> ""), e.Sift.msg))

(* who will own a new den: a manager may hand it to anyone who owns dens; a rep keeps their own *)
let owner_for ~uid wanted =
  if wanted = "" || wanted = uid || not (Access.can uid Access.manage) then (uid, Access.handle_of uid)
  else
    match Access.staff wanted with
    | Some s when Staff.owns s.role -> (s.id, s.handle)
    | _ -> raise (Invalid ("owner", "Pick someone who owns dens — a rep or a manager"))

let region_of s = match Region.canonical s with Some r -> r | None -> raise (Invalid ("region", "Pick one of the route's regions"))

let[@workflow] add_den
    ((uid : string), (name : string), (region : string), (size : string), (tags : string), (phone : string), (owner : string)) :
    Den.t * string =
  Access.require uid Access.write;
  let owner, owner_handle = owner_for ~uid owner in
  let t = now () in
  let den =
    checked Den.codec
      { id = ""; name = String.trim name; region = region_of region; size = (if size = "" then "burrow" else size);
        tags = Den.tags_of_string tags; phone = String.trim phone; owner; owner_handle; batch = ""; created_at = t;
        updated_at = t }
  in
  if List.exists (fun (x : Den.t) -> Den.same_name x.name den.name) (Den.where []) then
    raise (Invalid ("name", "There's already a den called " ^ den.name));
  (Den.create den, Access.handle_of uid)

let[@workflow] edit_den
    ((uid : string), (id : string), (name : string), (region : string), (size : string), (tags : string), (phone : string)) :
    Den.t =
  let d = Access.writable ~uid id in
  let d' =
    checked Den.codec
      { d with name = String.trim name; region = region_of region; size; tags = Den.tags_of_string tags;
        phone = String.trim phone; updated_at = now () }
  in
  if d'.name <> d.name then
    List.iter (fun (x : Deal.t) -> ignore (Deal.save { x with den_name = d'.name })) (Deal.where Deal.([%q den = id]));
  Den.save d'

let[@workflow] add_fox ((uid : string), (den : string), (name : string), (email : string), (title : string)) : Fox.t =
  let d = Access.writable ~uid den in
  let fox =
    checked Fox.codec
      { id = ""; den = d.id; name = String.trim name; email = String.lowercase_ascii (String.trim email);
        title = String.trim title; owner = d.owner; batch = ""; created_at = now () }
  in
  ignore (Den.save { d with updated_at = now () });
  Fox.create fox

(* ── deals ───────────────────────────────────────────────────────────────────────────────────────── *)

let deal ~uid id =
  match Deal.find_one Deal.([%q id = id]) with
  | Some d -> ignore (Access.writable ~uid d.den); d
  | None -> raise Access.Hidden

let[@workflow] add_deal ((uid : string), (den : string), (title : string), (value : int)) : Deal.t * string =
  let d = Access.writable ~uid den in
  let t = now () in
  let deal =
    checked Deal.codec
      { id = ""; den = d.id; den_name = d.name; title = String.trim title; stage = Sniffing; value; owner = d.owner;
        owner_handle = d.owner_handle; touched_at = t; nudged_at = 0.; created_at = t }
  in
  ignore (Den.save { d with updated_at = t });
  (Deal.create deal, Access.handle_of uid)

(* move a deal along the pipeline (or back): the deal, the stage it left, and who moved it *)
let[@workflow] move_deal ((uid : string), (id : string), (stage : Deal.stage)) : Deal.t * Deal.stage * string =
  let d = deal ~uid id in
  if d.stage = stage then (d, stage, Access.handle_of uid)
  else (Deal.save { d with stage; touched_at = now () }, d.stage, Access.handle_of uid)

(* ── notes ───────────────────────────────────────────────────────────────────────────────────────── *)

(* a note on a den — the timeline's one hand-written kind; it counts as touching the den's open deals *)
let[@workflow] add_note ((uid : string), (den : string), (text : string)) : Entry.t =
  let d = Access.writable ~uid den in
  let t = now () in
  let entry = checked Entry.codec { id = ""; den = d.id; at = t; who = Access.handle_of uid; kind = Note; text = String.trim text; batch = "" } in
  List.iter
    (fun (x : Deal.t) -> if Deal.is_open x.stage then ignore (Deal.save { x with touched_at = t }))
    (Deal.where Deal.([%q den = d.id]));
  ignore (Den.save { d with updated_at = t });
  Entry.create entry

(* ── the bulk reassign ───────────────────────────────────────────────────────────────────────────── *)

(* the dens a bulk action means: the ids picked on the page — or, for "all matching", the VIEW (its
   canonical query string, view.ml), re-evaluated here over what [uid] can see with the very code the
   browser filtered with. So "all 240 matching" is the 240 the server finds now, never a stale id list. *)
let targets ~uid ~(ids : string list) ~(matching : string) : Den.t list =
  let seen = Den.where (Access.visible uid) in
  if matching <> "" then
    let v = View.of_query (Paw.Http.parse_query matching) in
    View.Dens.all ~me:uid ~default:(Access.default_owner uid) { v with page = 1 } seen
  else List.filter (fun (d : Den.t) -> List.mem d.id ids) seen

type handover = { den : Den.t; from : string; to_ : string; by : string }

(* hand dens to another owner — with all their deals and people (a deal, a fox, is always its den's
   owner's: that is what lets a rep see exactly their own patch). One handover per den that changed hands. *)
let[@workflow] reassign ((uid : string), (ids : string list), (matching : string), (to_ : string)) : handover list =
  Access.require uid Access.manage;
  let target = match Access.staff to_ with Some s when Staff.owns s.role -> s | _ -> raise (Invalid ("to", "Pick a rep or a manager to hand them to")) in
  let t = now () and by = Access.handle_of uid in
  targets ~uid ~ids ~matching
  |> List.filter (fun (d : Den.t) -> d.owner <> target.id)
  |> List.map (fun (d : Den.t) ->
         let moved = Den.save { d with owner = target.id; owner_handle = target.handle; updated_at = t } in
         List.iter
           (fun (x : Deal.t) -> ignore (Deal.save { x with owner = target.id; owner_handle = target.handle }))
           (Deal.where Deal.([%q den = d.id]));
         List.iter (fun (f : Fox.t) -> ignore (Fox.save { f with owner = target.id })) (Fox.where Fox.([%q den = d.id]));
         { den = moved; from = d.owner_handle; to_ = target.handle; by })
