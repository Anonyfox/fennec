(* A server that an edit keeps from starting: what `fennec dev` tells of it, to a person and to an agent. *)

module E2e = Fennec_e2e.Make (Hunt)
module S = Hunt.System
open Yojson.Safe.Util

(* the newest event of the agent's journal that is no "building" *)
let latest sb =
  S.read sb "agent/events.jsonl" |> String.split_on_char '\n'
  |> List.filter_map (fun line -> match Yojson.Safe.from_string line with e when to_string (member "kind" e) <> "building" -> Some e | _ | (exception Yojson.Json_error _) -> None)
  |> List.rev |> List.hd

let kind e = to_string (member "kind" e)
let summary e = to_string (member "summary" e)

let%system "an edit that keeps the server from starting is told as that, and its repair too" = fun sb ->
  let server = Filename.concat (E2e.app_dir ()) "server.ml" in
  let dev = E2e.dev sb ~args:[ "--agent-dir=" ^ Filename.concat (S.dir sb) "agent" ] in
  E2e.ready dev;
  let next after = S.wait_until ~timeout:30. (fun () -> latest sb <> after); latest sb in
  let ready = latest sb in
  let crash =
    S.with_edit sb server (fun s -> "let () = failwith \"no way in\"\n" ^ s) (fun () ->
        let crash = next ready in
        S.wait_output dev ~timeout:30. "does not stay up";
        crash)
  in
  S.check "it is no success" (kind crash = "server_crash");
  S.check "with the edit and the error" (List.for_all (S.contains (summary crash)) [ "server.ml changed"; "does not start"; "no way in" ]);
  S.check "it counts as a problem of the edit" (List.length (to_list (member "findings" crash)) = 1);
  let said = List.length (String.split_on_char '\n' (S.output dev) |> List.filter (fun l -> S.contains l "no way in")) in
  S.check "shown once, however often it is tried" (said = 1);
  let repair = next crash in
  S.check "the repair is told" (kind repair = "reload" && S.contains (summary repair) "server.ml");
  S.check "and true" ((S.request 4001 "/").status = 200);
  (* repaired while the server is tried again and again: a try is the first to find the new binary, before its build is done *)
  let tries = Filename.concat (S.dir sb) "tries" in
  let counted = Printf.sprintf "let () = Out_channel.with_open_gen [ Open_append; Open_creat ] 0o644 %S (fun out -> output_char out '.'); failwith \"no way in\"\n" tries in
  S.with_edit sb server (( ^ ) counted) (fun () -> S.wait_until ~timeout:30. (fun () -> S.exists sb "tries" && String.length (S.read sb "tries") >= 4));
  S.wait_until ~timeout:30. (fun () -> List.mem (kind (latest sb)) [ "reload"; "idle" ]);
  S.check "such a repair is told the same way" (kind (latest sb) = "reload" && S.contains (summary (latest sb)) "server.ml")
