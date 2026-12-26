(* The workflow runtime — the machinery behind the [@workflow] ppx. Userland writes ORDINARY functions
   tagged [@workflow], and reactions tagged [@after f] / [@before f]; the ppx lowers each workflow to a
   call to {!exec} plus two typed registration lists, so the function still reads like a normal function
   and the transaction + reactions are transparent. You rarely touch this module directly. *)


exception Cyclic_reaction of string

(* The runtime half of the circuit-breaker: a fiber-local stack of the workflows currently inside their
   own reaction cascade. (The compile-time half — the ppx + module dependency cycles — rejects cyclic
   [@after]/[@before] graphs; this catches a reaction whose BODY calls back into a workflow that
   cascades to it.) Fiber-local so concurrent requests don't see each other's stack, with the usual
   no-scheduler fallback for unit tests. *)
let _active_key : string list Eio.Fiber.key = Eio.Fiber.create_key ()
let _active_fallback = ref []

let active () =
  match (try Eio.Fiber.get _active_key with Stdlib.Effect.Unhandled _ -> None) with
  | Some l -> l
  | None -> !_active_fallback

let with_active name f =
  match (try `Eio (ignore (Eio.Fiber.get _active_key : string list option)) with Stdlib.Effect.Unhandled _ -> `Plain) with
  | `Eio () -> Eio.Fiber.with_binding _active_key (name :: active ()) f
  | `Plain ->
      let saved = !_active_fallback in
      _active_fallback := name :: saved;
      Fun.protect f ~finally:(fun () -> _active_fallback := saved)

(* an after-hook is isolated: a failing reaction must not break the workflow result or its siblings,
   but it is logged so a swallowed failure stays visible *)
let safe_after name r h =
  try h r
  with
  | (Stack_overflow | Out_of_memory) as e -> raise e
  | e -> Printf.eprintf "fennec: reaction after %s raised: %s\n%!" name (Printexc.to_string e)

(* an ambient flag, set while an after-hook (a post-commit reaction/effect) runs. An effect verb such as
   [Mail.send] reads it to tell it is in an EFFECT context and should hand the effect to the durable
   outbox — even though the transaction has already committed and so [Burrow_db.in_transaction ()] is now [false].
   Fiber-local, with the usual no-scheduler fallback for unit tests. *)
let _in_effect_key : bool Eio.Fiber.key = Eio.Fiber.create_key ()
let _in_effect_fallback = ref false

let in_effect () =
  match (try Eio.Fiber.get _in_effect_key with Stdlib.Effect.Unhandled _ -> None) with
  | Some b -> b
  | None -> !_in_effect_fallback

let with_effect f =
  match (try `Eio (ignore (Eio.Fiber.get _in_effect_key : bool option)) with Stdlib.Effect.Unhandled _ -> `Plain) with
  | `Eio () -> Eio.Fiber.with_binding _in_effect_key true f
  | `Plain ->
      let saved = !_in_effect_fallback in
      _in_effect_fallback := true;
      Fun.protect f ~finally:(fun () -> _in_effect_fallback := saved)

(* [exec ~name ~befores ~afters arg body] is what a [@workflow] function compiles to: run the
   before-guards then the body in ONE transparent transaction (commit on return, roll back on raise,
   read-your-writes); on commit, fire the after-hooks with the RESULT — deferred to the outermost
   commit (so a nested workflow's reactions fire once the whole thing is durable) and isolated. The
   re-entrancy guard raises {!Cyclic_reaction} if this workflow is already in its own cascade. Fully
   generic + type-safe: [befores : ('a -> unit) list], [afters : ('r -> unit) list]. *)
let exec ~name ~befores ~afters arg body =
  if List.mem name (active ()) then raise (Cyclic_reaction name);
  with_active name (fun () ->
      let r = Burrow_db.transaction (fun () -> List.iter (fun g -> g arg) befores; body ()) in
      List.iter (fun h -> Burrow_db.on_commit (fun () -> with_effect (fun () -> safe_after name r h))) afters;
      r)

exception%fixture Boom

let%fixture count c = List.length (Fennec_data.find c (Burrow_core.Backend.query ()))
let%fixture add c name = ignore (Fennec_data.insert c (Bson.doc [ ("name", Bson.str name) ]))

(* what the ppx makes of [let[@workflow] f arg = body] *)
let%fixture workflow ?(befores = []) ?(afters = []) name arg body = exec ~name ~befores ~afters arg body

let%test "what comes after a workflow has its result, once all is kept" =
  let c = Fennec_data.in_memory () and log = ref [] in
  let r = workflow "place" ~afters:[ (fun r -> log := (r, count c) :: !log) ] "ada" (fun () -> add c "ada"; "ADA") in
  r = "ADA" && count c = 1 && !log = [ ("ADA", 1) ]

let%test "a workflow that raises has written nothing, and nothing comes after it" =
  let c = Fennec_data.in_memory () and log = ref [] in
  Hunt_unit.raised (fun () -> workflow "w" ~afters:[ (fun () -> log := "after" :: !log) ] () (fun () -> add c "x"; raise Boom)) = Some Boom
  && count c = 0 && !log = []

let%test "what comes before a workflow can refuse it" =
  let c = Fennec_data.in_memory () in
  Hunt_unit.raised (fun () -> workflow "w" ~befores:[ (fun () -> raise Boom) ] () (fun () -> add c "x")) = Some Boom && count c = 0

let%test "a workflow in another one is a part of it: if the outer one raises, neither has written, and nothing comes after either" =
  let c = Fennec_data.in_memory () and log = ref [] in
  let told name = [ (fun () -> log := name :: !log) ] in
  let inner () = workflow "inner" ~afters:(told "inner") () (fun () -> add c "inner") in
  Hunt_unit.raised (fun () -> workflow "outer" ~afters:(told "outer") () (fun () -> inner (); add c "outer"; raise Boom)) = Some Boom
  && count c = 0 && !log = []

let%test "what comes after the inner workflow waits for the outer one, and is first" =
  let c = Fennec_data.in_memory () and log = ref [] in
  let told name = [ (fun () -> log := (name, count c) :: !log) ] in
  let inner () = workflow "inner" ~afters:(told "inner") () (fun () -> add c "inner") in
  workflow "outer" ~afters:(told "outer") () (fun () -> inner (); add c "outer");
  List.rev !log = [ ("inner", 2); ("outer", 2) ]

let%test "a workflow whose own reaction calls it again is stopped at the first turn" =
  let n = ref 0 in
  let rec a () = workflow "a" ~afters:[ (fun () -> incr n; a ()) ] () ignore in
  a ();
  !n = 1
