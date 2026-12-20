(* A listing's lifecycle — the state machine in ONE place. [next] is the table (a move it does not list is
   illegal); [allowed] says who may make each move; [move] is the one guarded door every change of status
   walks through: it re-reads the listing inside the transaction (a button may be stale), checks the
   table, checks the actor, and appends the audit line (who, when, why). Nothing else in the app writes
   [status]. *)

type action = Submit | Withdraw | Approve | Reject | Take_down | Expire | Renew | Fill

(* who is moving it: a signed-in person, or the clock (the expiry job) *)
type actor = User of string | System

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

let all = [ Submit; Withdraw; Approve; Reject; Take_down; Expire; Renew; Fill ]

(* the employer's moves, the moderator's, and the clock's *)
let by_employer = function Submit | Withdraw | Renew | Fill -> true | _ -> false
let by_moderator = function Approve | Reject | Take_down -> true | _ -> false

let allowed actor (l : Listing.t) a =
  match actor with
  | System -> a = Expire
  | User uid ->
    (by_employer a && Access.owns uid l.org) || (by_moderator a && Access.can uid Access.moderate)

(* the employer's buttons on a listing in [s] — what the dashboard renders *)
let employer_actions (s : Listing.status) = List.filter (fun a -> by_employer a && next s a <> None) all

let slug = function
  | Submit -> "submit" | Withdraw -> "withdraw" | Approve -> "approve" | Reject -> "reject"
  | Take_down -> "take-down" | Expire -> "expire" | Renew -> "renew" | Fill -> "fill"

let of_slug s = List.find_opt (fun a -> slug a = s) all

let label = function
  | Submit -> "Submit for review" | Withdraw -> "Back to draft" | Approve -> "Approve" | Reject -> "Send back"
  | Take_down -> "Take down" | Expire -> "Expire" | Renew -> "Renew for 30 days" | Fill -> "Mark as filled"

exception Illegal of Listing.status * action
exception Reason_required

(* who may not make a move is told the shared way: an employer's move on a den that isn't theirs is not
   found (another employer's den is nobody else's business); a moderator's move by anyone else is
   forbidden, in words *)
let refuse actor (l : Listing.t) a =
  match actor with
  | User uid when by_employer a && not (Access.owns uid l.org) -> Fennec.not_found ()
  | _ -> Fennec.forbidden (if by_moderator a then "Only a moderator can do that" else "That is not yours to do")

let needs_reason = function Reject | Take_down -> true | _ -> false

(* THE door. [note] is the reason (required to send back or take down — it is emailed). *)
let[@workflow] move ((actor : actor), (id : string), (a : action), (note : string)) : Listing.t =
  let note = String.trim note in
  match Listing.find_one Listing.([%q id = id]) with
  | None -> Fennec.not_found ()
  | Some l -> (
    match next l.status a with
    | None -> raise (Illegal (l.status, a))
    | Some status ->
      if not (allowed actor l a) then refuse actor l a;
      if needs_reason a && note = "" then raise Reason_required;
      let now = Fennec_pulse_app.Schedule.now () in
      let by, who = match actor with User uid -> (uid, Access.label_of uid) | System -> ("system", "Denhunt") in
      let published_at, renew_mailed =
        match a with Approve | Renew -> (now, false) | _ -> (l.published_at, l.renew_mailed)
      in
      Listing.save
        { l with
          status;
          published_at;
          renew_mailed;
          reason = (if needs_reason a then note else l.reason);
          history = l.history @ [ { Listing.Event.status; by; who; at = now; note } ] })

(* the employer hears about every move a moderator or the clock made — the last two audit lines say which
   (their own moves — submit, withdraw, renew, fill — need no email) *)
let[@after move] tell_employer (l : Listing.t) =
  match List.rev l.history with
  | { status = Published; _ } :: { status = Pending; _ } :: _ -> Mails.approved l
  | { status = Rejected; _ } :: { status = Published; _ } :: _ -> Mails.taken_down l
  | { status = Rejected; _ } :: _ -> Mails.rejected l
  | { status = Expired; _ } :: _ -> Mails.expired l
  | _ -> ()

let%test "the table: only listed moves are legal" =
  next Draft Submit = Some Pending && next Rejected Submit = Some Pending && next Pending Approve = Some Published
  && next Pending Reject = Some Rejected && next Published Take_down = Some Rejected
  && next Published Expire = Some Expired && next Expired Renew = Some Published && next Published Fill = Some Filled
  && next Draft Approve = None && next Pending Expire = None && next Filled Renew = None && next Expired Expire = None
  && next Rejected Approve = None && next Filled Submit = None

let%test "the clock may only expire; nothing else is the clock's" =
  let l = Finder.sample () in
  allowed System l Expire && List.for_all (fun a -> a = Expire || not (allowed System l a)) all

let%test "an employer's buttons are exactly the legal employer moves" =
  employer_actions Draft = [ Submit ] && employer_actions Pending = [ Withdraw ]
  && employer_actions Published = [ Renew; Fill ] && employer_actions Expired = [ Renew; Fill ]
  && employer_actions Rejected = [ Submit ] && employer_actions Filled = []

let%test "every action slug round-trips" = List.for_all (fun a -> of_slug (slug a) = Some a) all
