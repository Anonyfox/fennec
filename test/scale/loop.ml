type t = { pid : int; journal : string; output : string }
type told = { kind : string; summary : string; wrong : string list; failing : string list; passed : int; failed : int; build_ms : int option }

let read file = try In_channel.with_open_bin file In_channel.input_all with Sys_error _ -> ""

let rec files_below ~root folder =
  let there = Filename.concat root folder in
  if not (Sys.file_exists there) then []
  else List.concat_map (fun name -> let path = Filename.concat folder name in if Sys.is_directory (Filename.concat root path) then files_below ~root path else [ path ]) (Array.to_list (Sys.readdir there))

let write dir files =
  List.iter
    (fun (file, text) ->
      let path = Filename.concat dir file in
      if read path <> text || not (Sys.file_exists path) then Fennec_dev.Scaffold.write_file path text)
    files

let until ?(limit = 120.) asked =
  let ends = Unix.gettimeofday () +. limit in
  let rec go () = asked () || (Unix.gettimeofday () < ends && (Unix.sleepf 0.002; go ())) in
  go ()

(* a line that is being written has no end yet *)
let events t =
  let text = read t.journal in
  let whole = match String.rindex_opt text '\n' with Some i -> String.sub text 0 i | None -> "" in
  List.filter_map (fun line -> if line = "" then None else Some (Yojson.Safe.from_string line)) (String.split_on_char '\n' whole)

let field name event = Yojson.Safe.Util.member name event
let text name event = match field name event with `String s -> s | _ -> ""
let id event = match field "id" event with `Int n -> n | _ -> 0
let mark t = List.fold_left (fun last event -> max last (id event)) 0 (events t)

let verdict event =
  let number name = Option.value (int_of_string_opt (text name event)) ~default:0 in
  let found = match field "findings" event with `List found -> found | _ -> [] in
  let of_kind kind = List.filter (fun finding -> String.starts_with ~prefix:(kind ^ "|") (text "key" finding)) found in
  let wrong = List.map (text "file") (of_kind "build") in
  (* test|<file>|<name> *)
  let failing = List.map (fun finding -> match String.split_on_char '|' (text "key" finding) with _ :: _ :: name -> String.concat "|" name | _ -> "") (of_kind "test") in
  { kind = text "kind" event; summary = text "summary" event; wrong; failing; passed = number "tests_passed"; failed = number "tests_failed"; build_ms = (match field "ms" event with `Int n -> Some n | _ -> None) }

(* The answer to the save before can come just after the next one, and what it says of tests is not said again. *)
let told ?limit ?about t ~after =
  let is_about event =
    match about, field "trigger" event with
    | None, _ -> true
    | Some file, `List files -> List.exists (function `String one -> one = file || String.ends_with ~suffix:("/" ^ file) one | _ -> false) files
    | Some _, _ -> false
  in
  let rec first before = function
    | [] -> None
    | event :: rest -> if is_about event then Some { (verdict event) with failing = before @ (verdict event).failing } else first (before @ (verdict event).failing) rest
  in
  let found = ref None in
  let there () =
    found := first [] (List.filter (fun event -> id event > after && text "kind" event <> "building") (events t));
    !found <> None
  in
  ignore (until ?limit there);
  match !found with Some told -> told | None -> failwith ("nothing was told. " ^ t.output ^ " has what it printed")

let get ~port address =
  let socket = Unix.socket PF_INET SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> Unix.close socket) @@ fun () ->
  match Unix.connect socket (ADDR_INET (Unix.inet_addr_loopback, port)) with
  | exception Unix.Unix_error _ -> (0, "")
  | () -> (
    let asked = Printf.sprintf "GET %s HTTP/1.0\r\nHost: localhost:%d\r\nConnection: close\r\n\r\n" address port in
    ignore (Unix.write_substring socket asked 0 (String.length asked));
    let answer = Buffer.create 65536 and piece = Bytes.create 65536 in
    let rec go () =
      match Unix.read socket piece 0 65536 with
      | 0 | (exception Unix.Unix_error _) -> ()
      | n -> Buffer.add_subbytes answer piece 0 n; go ()
    in
    go ();
    let answer = Buffer.contents answer in
    match String.split_on_char ' ' answer with
    | _ :: status :: _ -> (Option.value (int_of_string_opt status) ~default:0, answer)
    | _ -> (0, ""))

let begun_again t ~after =
  let status = Filename.concat (Filename.dirname t.journal) "status" in
  let last = ref after and was = read status in
  let is_over () = last := max !last (match List.filter (fun event -> text "kind" event = "stopped") (events t) with [] -> 0 | stopped :: _ -> id stopped); read status <> was in
  if not (until is_over) then failwith ("it goes on with what it had before. " ^ t.output ^ " has what it printed");
  !last

let stop t =
  (try Unix.kill t.pid Sys.sigint with Unix.Unix_error _ -> ());
  (try ignore (Unix.waitpid [] t.pid) with Unix.Unix_error (ECHILD, _, _) -> ());
  let gave_up line = Fennec_dev.Scaffold.subst ~find:"could not go on by itself" ~repl:"" line <> line in
  match List.find_opt gave_up (String.split_on_char '\n' (read t.output)) with Some line -> failwith line | None -> ()

let start ?(is_right = true) ~fennec ~dir ~port () =
  (* the project has it, and the app can lie in a folder of that *)
  let rec project dir = if Sys.file_exists (Filename.concat dir "dune-project") then dir else project (Filename.dirname dir) in
  let agent = Filename.concat (project dir) ".fennec/agent" in
  Fennec_dev.Scaffold.mkdir_p agent;
  let output = Filename.concat agent "output.txt" in
  let out = Unix.openfile output [ O_WRONLY; O_CREAT; O_TRUNC ] 0o644 and nothing = Unix.openfile "/dev/null" [ O_RDONLY ] 0 in
  let journal = Filename.concat agent "events.jsonl" in
  if Sys.file_exists journal then Sys.remove journal;
  let before = Sys.getcwd () in
  Sys.chdir dir;
  let pid = Unix.create_process fennec [| fennec; "dev"; "--port"; string_of_int port |] nothing out out in
  Sys.chdir before;
  Unix.close out;
  Unix.close nothing;
  let t = { pid; journal; output } in
  let ended () = match Unix.waitpid [ WNOHANG ] pid with 0, _ -> false | _ -> true in
  let is kind = List.exists (fun event -> text "kind" event = kind) (events t) in
  let gone = ref false in
  if (not (until ~limit:600. (fun () -> is "ready" || is "build_failed" || (gone := ended (); !gone)))) || !gone || (is_right && is "build_failed") then begin
    if not !gone then stop t;
    failwith ("fennec dev does not serve:\n" ^ read output)
  end;
  t
