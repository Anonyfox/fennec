(* A row of [Presence] that no browser has renewed is of somebody who has left. *)
let[@every 15.] sweep_presence () =
  let cutoff = Fennec.Pulse.Schedule.now () -. Presence.ttl in
  ignore (Fennec.Pulse.remove Presence.collection ~where:Presence.([%q seen < cutoff]))
