(* See hook.mli. *)

let state ?dir input = match dir with Some dir -> dir | None -> Journal.default_dir ~root:(Payload.root input)

let ask ?dir ~timeout input request =
  let dir = state ?dir input in
  match Journal.door ~dir with None -> (dir, Door.Nobody) | Some path -> (dir, Door.ask path ~timeout request)

let call input = (Payload.session input, Payload.call input, Payload.files ~root:(Payload.root input) input)

(* A tool waits for this one, and nothing is answered. *)
let before ?dir input =
  if Payload.tool_kind input <> `Other then begin
    let session, call, files = call input in
    ignore (ask ?dir ~timeout:0. input (Began { session; call; files }))
  end

let after ?dir ~(harness : Harness.t) ~timeout input =
  let said =
    match Payload.tool_kind input with
    | `Other -> ""
    | (`Edit | `Shell) as kind -> (
      let began = Unix.gettimeofday () and session, call, files = call input in
      let dir, answer = ask ?dir ~timeout input (Ended { session; call; files }) in
      let record outcome =
        Answers.record ~dir ~harness:harness.id ~tool:(Option.value (Payload.tool input) ~default:"") ~kind:(match kind with `Edit -> "edit" | `Shell -> "shell") ~outcome
          ~ms:((Unix.gettimeofday () -. began) *. 1000.)
      in
      match answer with
      | Nobody -> ""
      (* it is told with the next one *)
      | Too_late -> record "timeout"; ""
      | Said "" -> record "silent"; ""
      | Said text -> record "verdict"; "Fennec dev feedback after this tool:\n" ^ text ^ "\n")
  in
  let event = match Payload.string input "hook_event_name" with Some name -> name | None -> Option.value (Payload.string input "hookEventName") ~default:"PostToolUse" in
  harness.render_feedback ~event ~text:said

let leaving ?dir ~(harness : Harness.t) ~timeout input =
  match harness.render_stop, Payload.string input "status" with
  (* one that its user has stopped, or that failed, ends there *)
  | None, _ | _, Some ("aborted" | "error") -> ""
  | Some render, _ -> (
    match ask ?dir ~timeout input (Leaves { session = Payload.session input }) with
    | _, (Nobody | Too_late | Said "") -> ""
    | _, Said why -> render why)

(* a dev server that knows of one save, in a.ml, and of what came of it *)
let%fixture with_server summary findings f =
  Hunt_unit.with_files [ ("a.ml", "") ] (fun dir ->
      let path = Filename.concat dir "door" in
      let door = Door.open_ path and desk = Desk.create () and is_over = Atomic.make false in
      let journal = Journal.start ~dir ~door:path ~root:dir () in
      Journal.emit journal ~kind:"ready" ~summary:"ready" ();
      Desk.told desk ~summary:"ready" ~tests:false ~reads:(fun _ -> []) [];
      Desk.saved desk [ "a.ml" ];
      Desk.told desk ~summary ~tests:true ~reads:(fun _ -> []) findings;
      let serve () =
        while not (Atomic.get is_over) do
          List.iter (fun (request, who) -> Desk.ask desk ~now:0. request who) (Door.requests door);
          List.iter (fun (who, text) -> Door.answer door who text) (Desk.answers desk ~is_deciding:false ~errors:(fun _ -> ("", 0)));
          ignore (Unix.select (Door.waiting door) [] [] 0.01)
        done;
        List.iter Unix.close (Door.waiting door)
      in
      let server = Domain.spawn serve in
      Fun.protect ~finally:(fun () -> Atomic.set is_over true; Domain.join server) (fun () -> f dir))

let%fixture edit () = Payload.read {|{"tool_name":"Edit","session_id":"s","tool_input":{"file_path":"a.ml"}}|}

let%test_unit "what is told reaches the model in its harness's shape, is measured, and a read is no question [budget 500ms: a server beside it]" =
  let problem = Finding.of_diagnostic ~file:"a.ml" ~message:"E1" ~text:"a.ml: E1" in
  with_server "build failed" [ problem ] (fun dir ->
      let harness = Claude.adapter and timeout = 2. in
      let read = after ~dir ~harness ~timeout (Payload.read {|{"tool_name":"Read"}|}) in
      let first = after ~dir ~harness ~timeout (edit ()) in
      let second = after ~dir ~harness ~timeout (edit ()) in
      Hunt_unit.check "a read" (read = "");
      Hunt_unit.check "the verdict" (Hunt_unit.contains first "a.ml: E1" && Hunt_unit.contains first "\"additionalContext\"");
      Hunt_unit.check "once" (second = "");
      Hunt_unit.check "both are measured" (Hunt_unit.contains (Answers.summary ~dir) "answer.edit.silent=n=1 " && Hunt_unit.contains (Answers.summary ~dir) "answer.edit.verdict=n=1 "))

let%test "without a dev server a hook says nothing" =
  Hunt_unit.with_files [ ("a.ml", "") ] (fun dir ->
      before ~dir (edit ());
      after ~dir ~harness:Claude.adapter ~timeout:2. (edit ()) = "" && leaving ~dir ~harness:Claude.adapter ~timeout:2. (edit ()) = "" && Answers.summary ~dir = "")

let%test "a turn that its user has stopped is not held [budget 500ms: a server beside it]" =
  with_server "build failed" [ Finding.of_diagnostic ~file:"a.ml" ~message:"E1" ~text:"a.ml: E1" ] (fun dir ->
      leaving ~dir ~harness:Claude.adapter ~timeout:2. (Payload.read {|{"session_id":"s","status":"aborted"}|}) = "")
