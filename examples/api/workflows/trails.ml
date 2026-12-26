(* Laying a trail, following it, giving it up. *)

module Pulse = Fennec.Pulse

let find slug = Trail.(find_one [%q slug = slug])

let rec free_slug () =
  let slug = String.lowercase_ascii (Pulse.Random.id ~n:8 ()) in
  if find slug = None then slug else free_slug ()

exception Taken

let[@workflow] lay ~key_id ~url slug =
  let slug = match slug with Some slug -> slug | None -> free_slug () in
  if find slug <> None then raise Taken;
  Trail.create { id = ""; slug; url; key_id; created_at = Stamp.now (); clicks = 0; last_click = ""; deleted = false }

let give_up (trail : Trail.t) = ignore (Trail.save { trail with deleted = true })

module Step = struct
  type t = { slug : string; referrer : string; at : string } [@@deriving model]
end

(* The click with its number, and what the webhooks are owed for it, are there together or not at all. If the same step comes a second
   time, its click is there already. *)
let[@workflow] count ~id { Step.slug; referrer; at } =
  if Click.(find_one [%q id = id]) = None then begin
    ignore (Click.create { id; slug; referrer; at });
    match find slug with
    | Some trail when not trail.deleted ->
      let trail = Trail.save { trail with clicks = trail.clicks + 1; last_click = at } in
      let key_id = trail.key_id in
      List.iter
        (fun (hook : Hook.t) -> if trail.clicks mod hook.every_n = 0 then Webhooks.click hook ~trail ~referrer ~at)
        Hook.(where [%q key_id = key_id])
    | _ -> ()
  end

(* Whoever follows a trail does not wait until that is counted. *)
let counting = Pulse.Outbox.define "click" Step.codec (fun ~id step -> count ~id step)
let followed slug ~referrer = Pulse.Outbox.send counting { Step.slug; referrer; at = Stamp.now () }

(* How many came from where, the most first. *)
let origins slug =
  let add counts (click : Click.t) =
    let host = match Click.host_of_referrer click.referrer with "" -> "direct" | host -> host in
    (host, 1 + Option.value (List.assoc_opt host counts) ~default:0) :: List.remove_assoc host counts
  in
  List.fold_left add [] Click.(where [%q slug = slug]) |> List.stable_sort (fun (_, a) (_, b) -> compare b a)
