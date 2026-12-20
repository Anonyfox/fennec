(* The timeline's automatic lines — REACTIONS, not part of the changes: each [@after] hook runs once its
   workflow has committed (never for one that rolled back) and writes one entry on the den, "<who> <what>".
   The record page streams them live. Notes are the one kind people write (Book.add_note). *)

module Pulse = Fennec_pulse_app

let write ?(batch = "") ~den ~who kind text =
  ignore (Entry.create { id = ""; den; at = Pulse.Schedule.now (); who; kind; text; batch })

let quoted s = "“" ^ s ^ "”"

let[@after Book.add_den] created (((d : Den.t), (who : string))) =
  write ~den:d.id ~who Created (if d.owner_handle = who then "added the den" else "added the den for " ^ d.owner_handle)

let[@after Book.add_deal] opened (((d : Deal.t), (who : string))) =
  write ~den:d.den ~who Stage (Printf.sprintf "opened %s — %s coins" (quoted d.title) (Deal.coins d.value))

let[@after Book.move_deal] moved (((d : Deal.t), (from : Deal.stage), (who : string))) =
  if from <> d.stage then
    write ~den:d.den ~who Stage
      (Printf.sprintf "moved %s from %s to %s" (quoted d.title) (Deal.stage_label from) (Deal.stage_label d.stage))

let[@after Book.reassign] handed (hs : Book.handover list) =
  List.iter (fun (h : Book.handover) -> write ~den:h.den.id ~who:h.by Assign (Printf.sprintf "gave the den to %s (was %s)" h.to_ h.from)) hs

(* stamped with the batch, so undoing the import takes these lines out with the dens *)
let[@after Sheet.apply_import] imported (((b : Import_batch.t), (dens : Den.t list))) =
  List.iter (fun (d : Den.t) -> write ~batch:b.id ~den:d.id ~who:b.by_handle Import ("brought the den in with " ^ quoted b.filename)) dens
