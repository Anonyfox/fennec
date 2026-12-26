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

(* each enum derives its everyday surface beside the codec: [statuses] / [status_slug] (the wire name —
   the URL word in /search?region=oasis&type=contract, so a form's <select> submits it as-is) /
   [status_of_slug] / [status_label] (the [@label], else the constructor) *)
type status = Draft | Pending [@label "In review"] | Published [@label "Live"] | Rejected | Expired | Filled
[@@deriving model]

type region =
  | Erg [@label "The Erg"]
  | Oasis [@label "Oasis towns"]
  | Wadi [@label "Wadi country"]
  | Plateau [@label "The Plateau"]
  | Coast
[@@deriving model]

type den_type =
  | Full_time [@name "full-time"] [@label "Full-time"]
  | Part_time [@name "part-time"] [@label "Part-time"]
  | Contract
  | Seasonal
[@@deriving model]

(* so the address of a search and the form of a listing need no table of their own *)
let%test "in an address and in a form a word is what is stored" =
  let same codec slug = List.for_all (fun v -> Sift.encode_json codec v = Printf.sprintf "%S" (slug v)) in
  same region_codec region_slug regions && same den_type_codec den_type_slug den_types && same status_codec status_slug statuses
  && List.for_all (fun d -> den_type_of_slug (den_type_slug d) = Some d) den_types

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

(* 42000 → "42k" — salaries are whole acorns a year; the board talks in thousands *)
let acorns n = if n mod 1000 = 0 then Printf.sprintf "%dk" (n / 1000) else Printf.sprintf "%.1fk" (float_of_int n /. 1000.)

let%test "in thousands" = acorns 38_000 = "38k" && acorns 38_500 = "38.5k"

(* the band as every card shows it: "38k–46k acorns a year" *)
let salary_label (l : t) =
  if l.salary_min = l.salary_max then acorns l.salary_min ^ " acorns a year"
  else acorns l.salary_min ^ "–" ^ acorns l.salary_max ^ " acorns a year"

(* the text a listing can still be edited in — a live, expired or filled listing is history *)
let editable (l : t) = match l.status with Draft | Rejected -> true | _ -> false


(* a listing is live for 30 days after (re)publishing; the renew reminder goes out 3 days before *)
let lifetime = Fur.Time.days 30
let reminder_at = Fur.Time.days 27
let expires_at (l : t) = l.published_at +. lifetime
