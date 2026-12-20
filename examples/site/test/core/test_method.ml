(* The dual-compiled web/methods/ SLOT FORM end to end: add_task is declared in web/methods/add_task.mlx
   as a plain typed function `string -> Task.t`. The fur ppx (-method) DERIVES the wire contract from the
   signature and registers the body as the server handler (via the method seam the facade installs);
   invoking it runs the handler + writes. Over MONGO_URL=:memory: under an Eio switch. *)

module Pulse = Fennec_pulse_app (* its module-init installs the method registrar *)

open Fennec_testing

let () =
  run ~db:":memory:" @@ fun () ->
  check "add_task is registered (slot form, contract derived from the signature)"
    (List.mem "add_task" (Pulse.R.method_names ()));
  let t = call Add_task.add_task "Buy milk" in
  check "the handler ran and returned the created Task" (t.Task.title = "Buy milk");
  check "the handler wrote the task" (List.length (Pulse.all Task.collection) = 1);

  (* the let%authorize slot (web/methods/echo.mlx): the guard runs server-side, BEFORE the handler, and
     reads its caller from the AMBIENT Pulse.user_id () — no inv parameter — so it can gate on WHO called.
     This is the table-stakes proof that a .mlx method sees its caller: the same call is allowed for a
     signed-in user and refused for an anonymous one. *)
  check "echo runs the handler when authed and the precondition holds" (call ~user:"u1" Echo.echo "hi" = "hi");
  check "echo's guard refuses an ANONYMOUS caller — it reads the ambient Pulse.user_id ()"
    (forbidden (fun () -> call Echo.echo "hi"));
  check "echo's guard still refuses on the failed precondition (empty message)"
    (forbidden (fun () -> call ~user:"u1" Echo.echo ""))
