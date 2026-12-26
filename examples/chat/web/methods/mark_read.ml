(* "I've seen this room up to here". The open room says so as messages arrive, and its badge is gone at once. *)
let access = signed_in
let call ~(room : string) ~(at : float) me : unit = Read.stamp ~user:me room at
let optimistic ~room ~at = Read.stamp room at
