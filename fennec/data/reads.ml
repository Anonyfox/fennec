type key = Query of string * Burrow_core.Backend.query | Number of string * Bson.t * Bson.t option | All of string
type read = { key : key; begin_ : changed:(unit -> unit) -> unit -> unit }
type t = read list

let none reads = reads = []
let noticed : t ref Eio.Fiber.key = Eio.Fiber.create_key ()

(* how many compute something of which this is to be known: as long as nobody does, a read costs no more than to see that *)
let asking = Atomic.make 0
let same_key a b = compare a.key b.key = 0

let note read =
  if Atomic.get asking > 0 then
    match Eio.Fiber.get noticed with
    | Some reads -> let read = read () in if not (List.exists (same_key read) !reads) then reads := read :: !reads
    | None | (exception Stdlib.Effect.Unhandled _) -> ()

let ask compute =
  let reads = ref [] in
  Atomic.incr asking;
  let answer = Fun.protect ~finally:(fun () -> Atomic.decr asking) (fun () -> Eio.Fiber.with_binding noticed reads compute) in
  (answer, !reads)

let watch reads ~changed =
  let begun = ref [] in
  let stop () = List.iter (fun stop -> stop ()) !begun in
  match List.iter (fun read -> begun := read.begin_ ~changed :: !begun) reads with () -> stop | exception e -> stop (); raise e

type ground = { still : unit -> bool; leave : unit -> unit }

let still ground = ground.still ()
let leave ground = ground.leave ()

let stand_on reads ~answer ?(same = ( = )) compute ~changed =
  let reads = ref reads and stop = ref (watch reads ~changed) and is_over = ref false in
  let still () =
    let now, read = ask compute in
    let is_same = same answer now in
    if is_same && (not !is_over) && not (List.compare_lengths read !reads = 0 && List.for_all (fun r -> List.exists (same_key r) !reads) read) then begin
      let next = watch read ~changed and before = !stop in
      if !is_over then next () else begin stop := next; reads := read; before () end
    end;
    is_same
  in
  { still; leave = (fun () -> if not !is_over then begin is_over := true; !stop () end) }
