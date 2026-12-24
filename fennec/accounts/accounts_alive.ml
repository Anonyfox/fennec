type seen = { uid : string; until : float }

type t = {
  now : unit -> float;
  guard : Mutex.t;
  seen : (string * float, seen) Hashtbl.t;
  mutable ended : int; (* how often something was *)
  mutable swept : float;
}

let good_for = 30.
let make ?(now = Unix.gettimeofday) () = { now; guard = Mutex.create (); seen = Hashtbl.create 64; ended = 0; swept = 0. }
let locked t f = Mutex.protect t.guard f

let look t key = locked t (fun () -> match Hashtbl.find_opt t.seen key with Some s when s.until > t.now () -> Ok () | _ -> Error t.ended)

let keep t key ~uid ~ended =
  locked t (fun () ->
      let now = t.now () in
      if now -. t.swept > good_for then begin
        t.swept <- now;
        Hashtbl.filter_map_inplace (fun _ s -> if s.until > now then Some s else None) t.seen
      end;
      if t.ended = ended then Hashtbl.replace t.seen key { uid; until = now +. good_for })

let is t ~sid ~since ~uid ask =
  match look t (sid, since) with
  | Ok () -> true
  | Error ended -> (
    match ask () with
    | Ok true -> keep t (sid, since) ~uid ~ended; true
    | Ok false -> false
    | Error _ -> true)

let forget t is_over =
  locked t (fun () ->
      t.ended <- t.ended + 1;
      Hashtbl.filter_map_inplace (fun (sid, _) s -> if is_over ~sid ~uid:s.uid then None else Some s) t.seen)

(* ---- inline tests ---- *)

let%fixture asked () =
  let clock = ref 1000. and asks = ref 0 in
  let t = make ~now:(fun () -> !clock) () in
  (t, clock, asks, fun ?(sid = "s") ?(meanwhile = ignore) answer -> is t ~sid ~since:1. ~uid:"ada" (fun () -> incr asks; meanwhile (); answer))

let%test "the store is asked once in half a minute, for each session" =
  let _, clock, asks, is = asked () in
  let all = List.init 5 (fun _ -> is (Ok true)) @ [ is ~sid:"other" (Ok true) ] in
  let first = !asks in
  clock := 1031.;
  List.for_all Fun.id all && first = 2 && (not (is (Ok false))) && !asks = 3

let%test "what has ended here is forgotten at once, also while somebody asks" =
  let t, _, _, is = asked () in
  let ends () = forget t (fun ~sid ~uid -> sid = "s" && uid = "ada") in
  ignore (is (Ok true));
  ends ();
  let after = is (Ok false) and while_asked = is ~meanwhile:ends (Ok true) in
  (after, while_asked, is (Ok false)) = (false, true, false)

let%test "a store that cannot say signs nobody out, and is asked again" =
  let _, _, asks, is = asked () in
  is (Error "down") && is (Error "down") && !asks = 2

let%test "those that nobody asks for any more are not kept" =
  let t, clock, _, is = asked () in
  List.iter (fun n -> ignore (is ~sid:(string_of_int n) (Ok true))) (List.init 100 Fun.id);
  clock := 1100.;
  ignore (is (Ok true));
  Hashtbl.length t.seen = 1
