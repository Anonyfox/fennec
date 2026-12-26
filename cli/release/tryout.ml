let patience = 60.

(* the log has a line of JSON for each request, and only those with an error in them say anything here *)
let worth_telling said =
  String.split_on_char '\n' said
  |> List.filter (fun line -> line <> "" && not (String.starts_with ~prefix:"{" line && not (Util.contains line {|"error":|})) && not (String.starts_with ~prefix:"[fennec] serving on" line))
  |> String.concat "\n"

let run ~exe =
  let exe = if Filename.is_implicit exe then Filename.concat "." exe else exe in
  let until = Unix.gettimeofday () +. patience in
  let is_late () = Unix.gettimeofday () > until in
  let ended = Fennec_dev.Command.run ~unless:is_late [ "/usr/bin/env"; "-i"; exe; "check" ] in
  if Fennec_dev.Command.succeeded ended then Ok (worth_telling (ended.err ^ ended.out))
  else if is_late () then Error (Printf.sprintf "it was started to ask for its pages, and has not come to an end within %.0f seconds.\n%s" patience (worth_telling (ended.err ^ ended.out)))
  else Error ("it was started to ask for its pages, and that has failed:\n" ^ worth_telling (ended.err ^ ended.out))

let%fixture trying script =
  let exe = Filename.temp_file "fennec-tryout" "" in
  Out_channel.with_open_bin exe (fun file -> output_string file ("#!/bin/sh\n" ^ script));
  Unix.chmod exe 0o755;
  Fun.protect ~finally:(fun () -> Sys.remove exe) (fun () -> run ~exe)

let%test "a program that ends well is told in its own words, and one that does not with what it logged of errors [budget 500ms: starts programs]" =
  trying {|echo '{"path":"/","status":200}'; echo "It starts, answers for 3 pages, and ends. $1$HOME"|} = Ok "It starts, answers for 3 pages, and ends. check"
  &&
  match trying {|echo '{"path":"/a","status":500,"error":"boom"}' >&2; echo "/a answers 500" >&2; exit 1|} with
  | Error why -> Hunt_unit.contains why "boom" && Hunt_unit.contains why "/a answers 500"
  | Ok _ -> false
