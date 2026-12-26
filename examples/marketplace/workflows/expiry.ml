(* The listing clock. Once a day (03:00 UTC) every live listing is checked against the job's own time
   (Schedule.now — the tick's time, so a test freezes it): 30 days after (re)publishing it expires (through
   the state machine, as the [System] actor — the expired email rides on that move); from day 27 its
   employer gets ONE renew reminder ([renew_mailed] remembers it; renewing resets it). *)

let sweep ~now =
  Listing.where Listing.([%q status = Published])
  |> List.iter (fun (l : Listing.t) ->
         let age = now -. l.published_at in
         if age >= Listing.lifetime then ignore (Transitions.move Transitions.System l.id Transitions.Expire "")
         else if age >= Listing.reminder_at && not l.renew_mailed then begin
           let l = Listing.save { l with renew_mailed = true } in
           Access.contact l.org (fun employer -> Listing_expiring.send_to employer l)
         end)

let[@cron "0 3 * * *"] expire_listings () = sweep ~now:(Fennec.Pulse.Schedule.now ())
