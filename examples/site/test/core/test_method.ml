(* The files of web/methods/ and web/publications/, asked as a browser asks them: [access] is asked first, knows who that is, and what goes over the
   wire is written and read. *)

module Pulse = Fennec.Pulse

open Fennec_testing

let () =
  run ~db:":memory:" @@ fun () ->
  check "a method is named like its file" (List.mem "add_task" (Pulse.R.method_names ()));
  let task = call (fun () -> Add_task.call ~title:"Buy milk") in
  check "it runs, and what it returns comes back" (task.Task.title = "Buy milk");
  check "it has written the task" (List.length (Pulse.all Task.collection) = 1);
  check "whoever watches has it" (List.map (fun t -> t#title) (sees (fun () -> Tasks.live ())) = [ "Buy milk" ]);

  let echo ?user message = call ?user (fun () -> Echo.call ~message) in
  check "who is signed in may" (echo ~user:"u1" "hi" = "hi");
  check "an anonymous caller may not" (refusal (fun () -> echo "hi") = Some "Sign in first");
  check "what else access asks for holds too" (refusal (fun () -> echo ~user:"u1" "") = Some Echo.nothing_to_echo)
