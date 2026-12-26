(* The one guarded door every change of a listing's status walks through: [move] re-reads the listing inside the transaction (a button may be
   stale), checks the table (lib/moves.ml), checks the actor, and appends the audit line (who, when, why). Nothing else in the app writes
   [status]. *)

include Moves

(* who is moving it: a signed-in person, or the clock (the expiry job) *)
type actor = User of string | System

let allowed actor (l : Listing.t) a =
  match actor with
  | System -> a = Expire
  | User uid ->
    (by_employer a && Access.owns uid l.org) || (by_moderator a && Access.can uid Access.moderate)

let%test "the clock may only expire; nothing else is the clock's" =
  let l = Finder.sample () in
  allowed System l Expire && List.for_all (fun a -> a = Expire || not (allowed System l a)) actions

exception Illegal of Listing.status * action
exception Reason_required

(* who may not make a move is told the shared way: an employer's move on a den that isn't theirs is not
   found (another employer's den is nobody else's business); a moderator's move by anyone else is
   forbidden, in words *)
let refuse actor (l : Listing.t) a =
  match actor with
  | User uid when by_employer a && not (Access.owns uid l.org) -> Fennec.not_found ()
  | _ -> Fennec.forbidden (if by_moderator a then "Only a moderator can do that" else "That is not yours to do")

(* THE door. [note] is the reason (required to send back or take down — it is emailed). *)
let[@workflow] move (actor : actor) (id : string) (a : action) (note : string) : Listing.t =
  let note = String.trim note in
  match Listing.find_one Listing.([%q id = id]) with
  | None -> Fennec.not_found ()
  | Some l -> (
    match next l.status a with
    | None -> raise (Illegal (l.status, a))
    | Some status ->
      if not (allowed actor l a) then refuse actor l a;
      if needs_reason a && note = "" then raise Reason_required;
      let now = Fennec.Pulse.Schedule.now () in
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
  Access.contact l.org @@ fun employer ->
  match List.rev l.history with
  | { status = Published; _ } :: { status = Pending; _ } :: _ -> Listing_approved.send_to employer l
  | { status = Rejected; _ } :: { status = Published; _ } :: _ -> Listing_taken_down.send_to employer l
  | { status = Rejected; _ } :: _ -> Listing_rejected.send_to employer l
  | { status = Expired; _ } :: _ -> Listing_expired.send_to employer l
  | _ -> ()
