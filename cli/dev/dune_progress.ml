(* See dune_progress.mli. A dune that builds or watches listens on a socket in its build folder. Asked for its progress it
   answers at once the first time and from then on when there is news, so there is one question at a time, and its answer
   is looked for when somebody wants to know. *)

open Csexp

type steps = { finished : int; known : int }
type talk = { socket : Unix.file_descr; mutable heard : string; mutable asked : int; mutable answered : int }
type t = { path : string; mutable talk : talk option; mutable said : steps option }

let named name value = List [ Atom name; value ]
let request id about params = List [ named "id" (Atom (string_of_int id)); named "method" (Atom about); named "params" params ]

let greeting =
  [ request 0 "initialize" (List [ named "dune_version" (List [ Atom "3"; Atom "17" ]); named "protocol_version" (Atom "0"); named "id" (Atom "fennec") ]);
    request 1 "version_menu" (List [ named "poll/progress" (List [ Atom "1"; Atom "2" ]) ]) ]

let question id = request id "poll/progress" (Atom "fennec")

(* ((id 2)(result (ok (Some (in_progress ((complete 157)(failed 0)(remaining 306))))))) *)
let steps_of answer =
  match field "result" answer with
  | Some (List [ Atom "ok"; List [ Atom "Some"; List [ Atom "in_progress"; counts ] ] ]) ->
    let count name = match field name counts with Some (Atom n) -> Option.value (int_of_string_opt n) ~default:0 | _ -> 0 in
    let finished = count "complete" + count "failed" in
    Some { finished; known = finished + count "remaining" }
  | _ -> None

(* a socket's path has room for a hundred bytes, so it is given from here *)
let from_here path =
  let here = Filename.concat (Sys.getcwd ()) "" in
  if String.starts_with ~prefix:here path then String.sub path (String.length here) (String.length path - String.length here) else path

let of_build_dir folder = { path = Filename.concat folder ".rpc/dune"; talk = None; said = None }

let close t =
  Option.iter (fun talk -> try Unix.close talk.socket with Unix.Unix_error _ -> ()) t.talk;
  t.talk <- None;
  t.said <- None

(* a dune that has gone is an error of this write, and no signal that ends fennec *)
let say talk messages =
  let text = String.concat "" (List.map to_string messages) in
  let before = Sys.signal Sys.sigpipe Signal_ignore in
  Fun.protect ~finally:(fun () -> Sys.set_signal Sys.sigpipe before) (fun () -> ignore (Unix.write_substring talk.socket text 0 (String.length text)))

let call t =
  let socket = Unix.socket ~cloexec:true PF_UNIX SOCK_STREAM 0 in
  let talk = { socket; heard = ""; asked = 2; answered = 0 } in
  t.talk <- Some talk;
  Unix.connect socket (ADDR_UNIX (from_here t.path));
  say talk (greeting @ [ question talk.asked ]);
  talk

let rec understand t talk =
  match take talk.heard with
  | None -> ()
  | Some (answer, rest) ->
    talk.heard <- rest;
    (match field "id" answer with
     | Some (Atom id) when id = string_of_int talk.asked -> talk.answered <- talk.asked; t.said <- steps_of answer
     | _ -> () (* what the greeting is answered with, or a word of dune's own *));
    understand t talk

let rec listen t talk =
  match Unix.select [ talk.socket ] [] [] 0. with
  | [], _, _ -> ()
  | _ ->
    let chunk = Bytes.create 4096 in
    let n = Unix.read talk.socket chunk 0 (Bytes.length chunk) in
    if n = 0 then raise End_of_file;
    talk.heard <- talk.heard ^ Bytes.sub_string chunk 0 n;
    understand t talk;
    listen t talk

let steps t =
  (try
     let talk = match t.talk with Some talk -> talk | None -> call t in
     listen t talk;
     if talk.answered = talk.asked then begin
       talk.asked <- talk.asked + 1;
       say talk [ question talk.asked ]
     end
   with Unix.Unix_error _ | End_of_file | Failure _ -> close t);
  t.said

(* ──── tests ──── *)

let%test_unit "asks and goes on, hears when there is something, and starts over with the next dune" =
  let chk = Hunt_unit.check in
  let folder = Filename.temp_dir ~temp_dir:(Sys.getcwd ()) "rpc" "" in
  Unix.mkdir (Filename.concat folder ".rpc") 0o700;
  let path = from_here (Filename.concat folder ".rpc/dune") in
  let dune = of_build_dir folder in
  chk "nobody is there yet" (steps dune = None);
  let door = Unix.socket ~cloexec:true PF_UNIX SOCK_STREAM 0 in
  Unix.bind door (ADDR_UNIX path);
  Unix.listen door 1;
  Fun.protect ~finally:(fun () ->
      close dune; Unix.close door; Sys.remove path; List.iter Unix.rmdir [ Filename.concat folder ".rpc"; folder ])
  @@ fun () ->
  chk "no answer is waited for" (steps dune = None);
  let line, _ = Unix.accept ~cloexec:true door in
  let asked () =
    let chunk = Bytes.create 4096 in
    let rec all text = match take text with Some (message, rest) -> message :: all rest | None -> [] in
    all (Bytes.sub_string chunk 0 (Unix.read line chunk 0 4096))
  in
  let answer id result =
    let text = to_string (List [ named "id" (Atom id); named "result" (List [ Atom "ok"; result ]) ]) in
    ignore (Unix.write_substring line text 0 (String.length text))
  in
  let progress state = List [ Atom "Some"; state ] in
  chk "greeted, then asked" (List.map (field "method") (asked ()) = List.map (fun m -> Some (Atom m)) [ "initialize"; "version_menu"; "poll/progress" ]);
  answer "0" (List []);
  answer "1" (List [ named "poll/progress" (Atom "2") ]);
  chk "a greeting is no news" (steps dune = None);
  answer "2" (progress (List [ Atom "in_progress"; List [ named "complete" (Atom "157"); named "failed" (Atom "1"); named "remaining" (Atom "306") ] ]));
  chk "what is done and what is known" (steps dune = Some { finished = 158; known = 464 });
  chk "it holds until there is news" (steps dune = Some { finished = 158; known = 464 });
  chk "one question at a time" (List.map (field "id") (asked ()) = [ Some (Atom "3") ]);
  answer "3" (progress (List [ Atom "success"; List [] ]));
  chk "nothing builds" (steps dune = None);
  Unix.close line;
  ignore (steps dune);
  chk "a dune that has gone" (steps dune = None)
