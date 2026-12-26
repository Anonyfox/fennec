(* A listing's lifecycle as a table: which move leads from where to where, and whose it is. Transitions makes them; the buttons are what the
   table allows. *)

type action =
  | Submit [@label "Submit for review"]
  | Withdraw [@label "Back to draft"]
  | Approve
  | Reject [@label "Send back"]
  | Take_down [@name "take-down"]
  | Expire
  | Renew [@label "Renew for 30 days"]
  | Fill [@label "Mark as filled"]
[@@deriving model]

let next (s : Listing.status) (a : action) : Listing.status option =
  match (s, a) with
  | (Draft | Rejected), Submit -> Some Pending
  | Pending, Withdraw -> Some Draft
  | Pending, Approve -> Some Published
  | Pending, Reject -> Some Rejected
  | Published, Take_down -> Some Rejected
  | Published, Expire -> Some Expired
  | (Published | Expired), Renew -> Some Published
  | (Published | Expired), Fill -> Some Filled
  | _ -> None

let%test "the table: only listed moves are legal" =
  next Draft Submit = Some Pending && next Rejected Submit = Some Pending && next Pending Approve = Some Published
  && next Pending Reject = Some Rejected && next Published Take_down = Some Rejected
  && next Published Expire = Some Expired && next Expired Renew = Some Published && next Published Fill = Some Filled
  && next Draft Approve = None && next Pending Expire = None && next Filled Renew = None && next Expired Expire = None
  && next Rejected Approve = None && next Filled Submit = None

(* the employer's moves and the moderator's; the clock's is Expire *)
let by_employer = function Submit | Withdraw | Renew | Fill -> true | _ -> false
let by_moderator = function Approve | Reject | Take_down -> true | _ -> false

(* the employer's buttons on a listing in [s] — what the dashboard renders *)
let employer_actions (s : Listing.status) = List.filter (fun a -> by_employer a && next s a <> None) actions

let%test "an employer's buttons are exactly the legal employer moves" =
  employer_actions Draft = [ Submit ] && employer_actions Pending = [ Withdraw ]
  && employer_actions Published = [ Renew; Fill ] && employer_actions Expired = [ Renew; Fill ]
  && employer_actions Rejected = [ Submit ] && employer_actions Filled = []

let needs_reason = function Reject | Take_down -> true | _ -> false
