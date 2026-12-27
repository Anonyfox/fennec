(* See hook.mli. *)

let ask ~root ~timeout request = match Journal.(door ~dir:(dir_of ~root)) with None -> Door.Nobody | Some path -> Door.ask path ~timeout request

(* A tool waits for this one, and nothing is answered. *)
let before input =
  if Payload.tool_kind input <> `Other then begin
    let root = Payload.root input in
    ignore (ask ~root ~timeout:0. (Began { session = Payload.session input; call = Payload.call input; files = Payload.files ~root input }))
  end

let after ~(harness : Harness.t) ~start ~timeout input =
  let told text = "Fennec dev feedback after this tool:\n" ^ text ^ "\n" in
  let said =
    match Payload.tool_kind input with
    | `Other -> ""
    | (`Edit | `Shell) as kind -> (
      let began = Unix.gettimeofday () and root = Payload.root input in
      let files = Payload.files ~root input in
      let record outcome =
        Answers.record ~dir:(Journal.dir_of ~root) ~harness:harness.id ~tool:(Option.value (Payload.tool input) ~default:"") ~kind:(match kind with `Edit -> "edit" | `Shell -> "shell") ~outcome
          ~ms:((Unix.gettimeofday () -. began) *. 1000.)
      in
      match ask ~root ~timeout (Ended { session = Payload.session input; call = Payload.call input; files }) with
      | Nobody -> ( match start ~root ~files with "" -> "" | text -> told text)
      (* it is told with the next one *)
      | Too_late -> record "timeout"; ""
      | Said "" -> record "silent"; ""
      | Said text -> record "verdict"; told text)
  in
  let event = match Payload.string input "hook_event_name" with Some name -> name | None -> Option.value (Payload.string input "hookEventName") ~default:"PostToolUse" in
  harness.render_feedback ~event ~text:said

let leaving ~(harness : Harness.t) ~timeout input =
  match harness.render_stop, Payload.string input "status" with
  (* one that its user has stopped, or that failed, ends there *)
  | None, _ | _, Some ("aborted" | "error") -> ""
  | Some render, _ -> (
    match ask ~root:(Payload.root input) ~timeout (Leaves { session = Payload.session input }) with
    | Nobody | Too_late | Said "" -> ""
    | Said why -> render why)

(* a dev server that knows of one save, in a.ml, and of what came of it *)
let%fixture with_server summary findings f =
  Hunt_unit.with_files [ ("dune-project", ""); ("a.ml", "") ] (fun root ->
      let path = Filename.concat root "door" in
      let door = Door.open_ path and desk = Desk.create ~about:"" and is_over = Atomic.make false in
      let journal = Journal.start ~door:path ~root:(Unix.realpath root) () in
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
      Fun.protect ~finally:(fun () -> Atomic.set is_over true; Domain.join server) (fun () -> f root))

let%fixture edit root = Payload.read (Printf.sprintf {|{"tool_name":"Edit","session_id":"s","cwd":%S,"tool_input":{"file_path":"a.ml"}}|} root)
let%fixture never ~root:_ ~files:_ = "started"

let%test_unit "what is told reaches the model in its harness's shape, is measured, and a read is no question [budget 500ms: a server beside it]" =
  let problem = Finding.of_diagnostic ~file:"a.ml" ~message:"E1" ~text:"a.ml: E1" in
  with_server "build failed" [ problem ] (fun root ->
      let after = after ~harness:Claude.adapter ~start:never ~timeout:2. and measured () = Answers.summary ~dir:(Journal.dir_of ~root) in
      let read = after (Payload.read {|{"tool_name":"Read"}|}) in
      let first = after (edit root) in
      let second = after (edit root) in
      Hunt_unit.check "a read" (read = "");
      Hunt_unit.check "the verdict" (Hunt_unit.contains first "a.ml: E1" && Hunt_unit.contains first "\"additionalContext\"");
      Hunt_unit.check "once" (second = "");
      Hunt_unit.check "both are measured" (Hunt_unit.contains (measured ()) "answer.edit.silent=n=1 " && Hunt_unit.contains (measured ()) "answer.edit.verdict=n=1 "))

let%test "without a dev server an edit can start one, and nothing else says a word" =
  Hunt_unit.with_files [ ("dune-project", ""); ("a.ml", "") ] (fun root ->
      let harness = Claude.adapter in
      let after ~start = after ~harness ~timeout:2. ~start in
      before (edit root);
      Hunt_unit.contains (after ~start:(fun ~root:_ ~files -> String.concat " " files) (edit root)) "a.ml"
      && after ~start:(fun ~root:_ ~files:_ -> "") (edit root) = ""
      && leaving ~harness ~timeout:2. (edit root) = "" && Answers.summary ~dir:(Journal.dir_of ~root) = "")

let%test "a turn that its user has stopped is not held [budget 500ms: a server beside it]" =
  with_server "build failed" [ Finding.of_diagnostic ~file:"a.ml" ~message:"E1" ~text:"a.ml: E1" ] (fun root ->
      let leaves status = leaving ~harness:Claude.adapter ~timeout:2. (Payload.read (Printf.sprintf {|{"session_id":"s","cwd":%S,"status":%S}|} root status)) in
      leaves "aborted" = "" && leaves "error" = "")
