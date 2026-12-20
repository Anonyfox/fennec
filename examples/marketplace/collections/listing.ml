(* A listing — one den on offer. It is only ever MOVED along its lifecycle by the guarded workflows in
   workflows/transitions.ml (the state machine in one place); editing its text is allowed only while it
   is a draft or was rejected. Every move appends to [history]: who did it, when, and why — the audit
   trail moderation depends on.

     draft ──submit──▶ pending ──approve──▶ published ──expire (30 d)──▶ expired
       ▲                 │  │                  │  │                         │
       └────withdraw─────┘  └─reject─▶ rejected ◀┘ take down       renew ───┘ (back to published)
                                          │ └──submit──▶ pending           fill ▶ filled

   Salary is in acorns a year and REQUIRED (a band, min–max): pay transparency is the modern norm, so
   the board renders it on every card and lets seekers filter by it. *)

type status = Draft | Pending | Published | Rejected | Expired | Filled [@@deriving model]
type region = Erg | Oasis | Wadi | Plateau | Coast [@@deriving model]
type den_type = Full_time [@name "full-time"] | Part_time [@name "part-time"] | Contract | Seasonal [@@deriving model]

(* one line of the audit trail: the status a move produced, by whom ([by] = user id, "system" for the
   clock), shown as [who], when, and the note (a rejection reason) *)
module Event = struct
  type t = { status : status; by : string; who : string; at : float; note : string } [@@deriving model]
end

type t = {
  id : string;
  slug : string; [@slug]
  org : string;
  org_name : string;
  title : string; [@trim] [@non_empty] [@max_len 90]
  summary : string; [@trim] [@non_empty] [@max_len 200]
  description : string; [@trim] [@non_empty] [@max_len 6000]
  region : region;
  den_type : den_type;
  remote : bool;
  salary_min : int; [@min 1]
  salary_max : int; [@min 1]
  status : status;
  reason : string;
  posted_by : string;
  created_at : float;
  published_at : float;
  renew_mailed : bool;
  history : Event.t list;
}
[@@deriving collection ~name:"listings"]

let () = [%index unique slug; status; org; posted_by; desc published_at]

let statuses = [ Draft; Pending; Published; Rejected; Expired; Filled ]
let regions = [ Erg; Oasis; Wadi; Plateau; Coast ]
let den_types = [ Full_time; Part_time; Contract; Seasonal ]

let status_slug = function
  | Draft -> "draft" | Pending -> "pending" | Published -> "published" | Rejected -> "rejected"
  | Expired -> "expired" | Filled -> "filled"

let status_label = function
  | Draft -> "Draft" | Pending -> "In review" | Published -> "Live" | Rejected -> "Rejected"
  | Expired -> "Expired" | Filled -> "Filled"

(* the URL word for a region / den type — the facet values in /search?region=oasis&type=contract, and the
   very wire names the codec stores (test/core pins that), so a form's <select> submits them as-is *)
let region_slug = function Erg -> "erg" | Oasis -> "oasis" | Wadi -> "wadi" | Plateau -> "plateau" | Coast -> "coast"

let region_label = function
  | Erg -> "The Erg" | Oasis -> "Oasis towns" | Wadi -> "Wadi country" | Plateau -> "The Plateau" | Coast -> "Coast"

let region_of_slug s = List.find_opt (fun r -> region_slug r = s) regions

let den_type_slug = function Full_time -> "full-time" | Part_time -> "part-time" | Contract -> "contract" | Seasonal -> "seasonal"
let den_type_label = function Full_time -> "Full-time" | Part_time -> "Part-time" | Contract -> "Contract" | Seasonal -> "Seasonal"
let den_type_of_slug s = List.find_opt (fun d -> den_type_slug d = s) den_types

(* 42000 → "42k" — salaries are whole acorns a year; the board talks in thousands *)
let acorns n = if n mod 1000 = 0 then Printf.sprintf "%dk" (n / 1000) else Printf.sprintf "%.1fk" (float_of_int n /. 1000.)

(* the band as every card shows it: "38k–46k acorns a year" *)
let salary_label (l : t) =
  if l.salary_min = l.salary_max then acorns l.salary_min ^ " acorns a year"
  else acorns l.salary_min ^ "–" ^ acorns l.salary_max ^ " acorns a year"

(* the text a listing can still be edited in — a live, expired or filled listing is history *)
let editable (l : t) = match l.status with Draft | Rejected -> true | _ -> false

let days = 86_400.

(* a listing is live for 30 days after (re)publishing; the renew reminder goes out 3 days before *)
let lifetime = 30. *. days
let reminder_at = 27. *. days
let expires_at (l : t) = l.published_at +. lifetime
