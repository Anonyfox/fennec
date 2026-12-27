open Fennec_parent_words

type fork = {
  number : int;
  mutable pid : int option;
  mutable line : Unix.file_descr option;
  heard : Buffer.t;
  mutable ended : Unix.process_status option;
  mutable is_over : bool;
  mutable is_unwanted : bool;
  mutable until : float option; (* it was asked to end, and has so much time *)
}

type state = Loading | Ready | Broken of string

type t = {
  process : int;
  parent : Unix.file_descr;
  calls : Unix.file_descr; (* here the forks call *)
  address : string;
  mutable unknown : Unix.file_descr list; (* of these nobody knows yet which one it is *)
  forks : (int, fork) Hashtbl.t;
  mutable state : state;
  mutable last : int;
  mutable is_closed : bool;
  mutable places : (Unix.sockaddr * bool) list;
  mutable lists : (int * string list) list; (* of files, that it knows by their numbers *)
}

let ( / ) = Filename.concat
let state t = t.state
let pid fork = fork.pid
let said fork = let text = Buffer.contents fork.heard in Buffer.clear fork.heard; text
let status fork = if fork.is_over then fork.ended else None
let does_not_fit status = status = Unix.WEXITED Fennec_parent_words.does_not_fit

let rec make_folder path = if not (Sys.file_exists path) then (make_folder (Filename.dirname path); try Unix.mkdir path 0o755 with Unix.Unix_error (EEXIST, _, _) -> ())
let rec finished pid = match Unix.waitpid [] pid with _, status -> status | exception Unix.Unix_error (EINTR, _, _) -> finished pid

(* what a program says, all of it *)
let run program words =
  let ear, mouth = Unix.pipe ~cloexec:true () in
  let pid = Unix.create_process program (Array.of_list (program :: words)) Unix.stdin mouth mouth in
  Unix.close mouth;
  let said = In_channel.input_all (Unix.in_channel_of_descr ear) in
  Unix.close ear;
  (finished pid, said)

(* What the texts come to is there already the next time: its folder is called by all that it is made of. Two that make it at once make the same. *)
let compile ~ocamlc ~folder ?(of_ = "") ~into texts options =
  let version = snd (run ocamlc [ "-version" ]) in
  let own = folder / Digest.to_hex (Digest.string (String.concat "\000" (of_ :: ocamlc :: version :: List.map snd texts @ options))) in
  let made = own / into in
  if Sys.file_exists made then Ok made
  else begin
    let making = Printf.sprintf "%s.%d" own (Unix.getpid ()) in
    make_folder making;
    let write (name, text) = Out_channel.with_open_bin (making / name) (fun out -> Out_channel.output_string out text); making / name in
    match run ocamlc ([ "-w"; "-a"; "-I"; making ] @ options @ List.map write texts @ [ "-o"; making / into ]) with
    | WEXITED 0, _ -> (try Unix.rename making own with Unix.Unix_error _ when Sys.file_exists made -> ()); Ok made
    | _, said -> Error said
  end

let program =
  let libraries = [ "-I"; "+unix"; "-I"; "+threads"; "-I"; "+compiler-libs"; "unix.cma"; "threads.cma"; "ocamlcommon.cma"; "ocamlbytecomp.cma" ] in
  compile ~into:"fennec_parent.bc" [ ("fennec_parent_words.ml", Carried.words); ("fennec_linker.ml", Carried.linker); ("fennec_parent.ml", Carried.parent) ] ("-linkall" :: libraries)

let ocamlrun ocamlc = let beside = Filename.dirname ocamlc / "ocamlrun" in if Sys.file_exists beside then beside else "ocamlrun"
let count = ref 0

(* The way of a socket has a hundred letters at most, so it is in the folder for such things and not in the project. *)
let address () = incr count; Filename.get_temp_dir_name () / Printf.sprintf "fennec-%d-%d.forks" (Unix.getpid ()) !count
let remove file = try Unix.unlink file with Unix.Unix_error _ -> ()

let broken t why =
  t.state <- Broken why;
  Hashtbl.iter (fun _ fork -> if not fork.is_over then (Option.iter Unix.close fork.line; fork.line <- None; fork.is_over <- true; if fork.ended = None then fork.ended <- Some (WSIGNALED Sys.sigkill))) t.forks;
  Hashtbl.reset t.forks

let is_gone = "the process that has the framework loaded has ended"
let ask t request = match t.state with Broken _ -> () | Loading | Ready -> ( try say t.parent (request : request) with Unix.Unix_error _ -> broken t is_gone)

let place_to_call () =
  let address = address () in
  remove address;
  let calls = Unix.socket ~cloexec:true PF_UNIX SOCK_STREAM 0 in
  Unix.bind calls (ADDR_UNIX address);
  Unix.listen calls 16;
  Unix.set_nonblock calls;
  (calls, address)

(* the program, and its environment *)
let to_run ~ocamlc ~folder ~stubs ~settings address =
  let paths = "CAML_LD_LIBRARY_PATH" in
  let stubs = String.concat ":" (stubs @ Option.to_list (Sys.getenv_opt paths)) in
  let settings = (Fennec_parent_words.address, address) :: (paths, stubs) :: settings in
  let is_set entry = List.exists (fun (name, _) -> String.starts_with ~prefix:(name ^ "=") entry) settings in
  let env = List.map (fun (name, value) -> name ^ "=" ^ value) settings @ List.filter (fun entry -> not (is_set entry)) (Array.to_list (Unix.environment ())) in
  Result.map (fun program -> ([| ocamlrun ocamlc; program |], Array.of_list env)) (program ~ocamlc ~folder)

let start ~ocamlc ~folder ~stubs ~settings archives =
  let calls, address = place_to_call () in
  match to_run ~ocamlc ~folder ~stubs ~settings address with
  | Error _ as wrong -> Unix.close calls; remove address; wrong
  | Ok (program, env) ->
    let ours, theirs = Unix.socketpair ~cloexec:true PF_UNIX SOCK_STREAM 0 in
    let process = Unix.create_process_env program.(0) program env theirs Unix.stderr Unix.stderr in
    Unix.close theirs;
    let t = { process; parent = ours; calls; address; unknown = []; forks = Hashtbl.create 8; state = Loading; last = 0; is_closed = false; places = []; lists = [] } in
    ask t (Load archives);
    Ok t

let again t ~ocamlc ~folder ~stubs ~settings archives =
  Result.map
    (fun (program, env) ->
      (match t.state with Broken _ -> () | Loading | Ready -> t.state <- Loading);
      ask t (Again { program; env });
      t.lists <- [];
      ask t (Load archives))
    (to_run ~ocamlc ~folder ~stubs ~settings t.address)

let changed t files = if files <> [] then ask t (Forget files)

let listen t ~keep sockets =
  let place socket =
    let address = Unix.getsockname socket in
    let is_ipv6 = match address with ADDR_INET (host, _) -> Unix.is_inet6_addr host | ADDR_UNIX _ -> false in
    (address, is_ipv6 && Unix.getsockopt socket IPV6_ONLY)
  in
  let is_kept = function Unix.ADDR_INET (_, port), _ -> List.mem port keep | ADDR_UNIX _, _ -> false in
  t.places <- List.filter is_kept t.places @ List.map place sockets;
  ask t (Listen t.places)

let tell_visitors t text = ask t (Answer text)

let list_of t files =
  match List.find_opt (fun (_, known) -> List.equal String.equal known files) t.lists with
  | Some (list, _) -> list
  | None ->
    t.last <- t.last + 1;
    t.lists <- (t.last, files) :: List.filteri (fun i _ -> i < Fennec_parent_words.most_lists - 1) t.lists;
    ask t (Files { list = t.last; files });
    t.last

let fork t ?(after = []) ~folder ~settings files =
  let list = list_of t files in
  t.last <- t.last + 1;
  let fork = { number = t.last; pid = None; line = None; heard = Buffer.create 256; ended = None; is_over = false; is_unwanted = false; until = None } in
  Hashtbl.replace t.forks fork.number fork;
  (match t.state with Broken why -> broken t why | Loading | Ready -> ask t (Fork { number = fork.number; folder; settings; list; after = List.map (fun other -> other.number) after }));
  fork

(* how long a fork may take to end by itself: a server lets those go who are waiting for an answer *)
let patience = 0.3
let tell pid signal = try Unix.kill pid signal with Unix.Unix_error _ -> ()

let stop fork =
  fork.is_unwanted <- true;
  match fork.pid with
  | Some pid when fork.ended = None && fork.until = None -> tell pid Sys.sigterm; fork.until <- Some (Unix.gettimeofday () +. patience)
  | _ -> ()

(* ---- what comes in ---- *)

let has_something line = match Unix.select [ line ] [] [] 0. with [], _, _ -> false | _ -> true | exception Unix.Unix_error (EINTR, _, _) -> false
let piece = Bytes.create 65536

let hear_word t =
  match (hear t.parent : word) with
  | exception (End_of_file | Unix.Unix_error _) -> broken t is_gone
  | Loaded None -> t.state <- Ready
  | Loaded (Some why) -> broken t why
  | Began { number; pid } -> Option.iter (fun fork -> fork.pid <- Some pid; if fork.is_unwanted then stop fork) (Hashtbl.find_opt t.forks number)
  | Ended { number; status } -> Option.iter (fun fork -> fork.ended <- Some status) (Hashtbl.find_opt t.forks number)

(* the first line is the name *)
let who t line =
  let rec name text = match Unix.read line piece 0 1 with 0 -> None | _ -> (match Bytes.get piece 0 with '\n' -> int_of_string_opt text | c -> name (text ^ String.make 1 c)) in
  match Option.bind (name "") (Hashtbl.find_opt t.forks) with
  | Some fork -> Unix.set_nonblock line; fork.line <- Some line
  | None | (exception Unix.Unix_error _) -> Unix.close line

let rec take_calls t =
  match Unix.accept ~cloexec:true t.calls with
  | line, _ -> Unix.clear_nonblock line; t.unknown <- line :: t.unknown; take_calls t
  | exception Unix.Unix_error _ -> ()

let rec read fork =
  match fork.line with
  | None -> ()
  | Some line -> (
    match Unix.read line piece 0 (Bytes.length piece) with
    | 0 -> Unix.close line; fork.line <- None
    | n -> Buffer.add_subbytes fork.heard piece 0 n; read fork
    | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) -> ()
    | exception Unix.Unix_error (EINTR, _, _) -> read fork
    | exception Unix.Unix_error _ -> Unix.close line; fork.line <- None)

let waiting t =
  if t.is_closed then []
  else (match t.state with Broken _ -> [] | Loading | Ready -> [ t.parent ]) @ (t.calls :: t.unknown) @ Hashtbl.fold (fun _ fork all -> Option.to_list fork.line @ all) t.forks []

let step t =
  if not t.is_closed then begin
    let rec words () = match t.state with (Loading | Ready) when has_something t.parent -> hear_word t; words () | _ -> () in
    take_calls t;
    words ();
    let speak, silent = List.partition has_something t.unknown in
    t.unknown <- silent;
    List.iter (who t) speak;
    let now = Unix.gettimeofday () in
    let look number fork over =
      read fork;
      match (fork.ended, fork.pid, fork.until) with
      (* what it has started itself may hold its line open, so nobody waits for the end of that *)
      | Some _, _, _ -> Option.iter Unix.close fork.line; fork.line <- None; fork.is_over <- true; number :: over
      | None, Some pid, Some until when now > until -> tell pid Sys.sigkill; over
      | None, _, _ -> over
    in
    List.iter (Hashtbl.remove t.forks) (Hashtbl.fold look t.forks [])
  end

let close t =
  if not t.is_closed then begin
    Hashtbl.iter (fun _ fork -> stop fork) t.forks;
    let until = Unix.gettimeofday () +. (2. *. patience) in
    while Hashtbl.length t.forks > 0 && Unix.gettimeofday () < until do
      ignore (try Unix.select (waiting t) [] [] 0.02 with Unix.Unix_error (EINTR, _, _) -> ([], [], []));
      step t
    done;
    t.is_closed <- true;
    broken t is_gone;
    List.iter Unix.close (t.parent :: t.calls :: t.unknown);
    remove t.address;
    tell t.process Sys.sigkill;
    ignore (finished t.process)
  end

(* ---- *)

let%fixture ocamlc () = String.trim (snd (run "/bin/sh" [ "-c"; "command -v ocamlc.opt || command -v ocamlc" ]))

(* some modules of an app, compiled, and a parent that has the first of them *)
let%fixture with_app files test =
  let folder = Unix.realpath (Filename.temp_dir "fennec-forks" "") in
  let compiler = ocamlc () in
  let compile (name, text) =
    let file = folder / (name ^ ".ml") in
    Out_channel.with_open_bin file (fun out -> output_string out text);
    match run compiler [ "-I"; folder; "-I"; "+unix"; "-c"; file ] with WEXITED 0, _ -> folder / (name ^ ".cmo") | _, said -> failwith said
  in
  let files = List.map compile files in
  let archive = folder / "package.cma" in
  ignore (run compiler [ "-a"; List.hd files; "-o"; archive ]);
  let t = Result.get_ok (start ~ocamlc:compiler ~folder:(folder / "parent") ~stubs:[] ~settings:[ ("SAID_TO_ALL", "all") ] [ archive ]) in
  Fun.protect ~finally:(fun () -> close t; ignore (run "/bin/rm" [ "-r"; folder ])) (fun () -> test t folder (List.tl files))

let%fixture rec until_ t what = if not (what ()) then (ignore (Unix.select (waiting t) [] [] 0.1); step t; until_ t what)
let%fixture all_of t fork = until_ t (fun () -> status fork <> None); (said fork, Option.get (status fork))

let%test_unit "one after another, each with the module as it is then [budget 5s: compiles some programs]" =
  let app = [ ("package", "let hello = \"hello \"\nlet times = ref 0"); ("first", "let () = incr Package.times; Printf.printf \"%s%s %s %d\\n%!\" Package.hello (Sys.getenv \"SAID_TO_ONE\") (Sys.getenv \"SAID_TO_ALL\") !Package.times"); ("wrong", "let () = failwith \"no\"") ] in
  with_app app @@ fun t folder files ->
  let first = List.nth files 0 and wrong = List.nth files 1 in
  let run ?(name = "me") files = all_of t (fork t ~folder ~settings:[ ("SAID_TO_ONE", name) ] files) in
  Hunt_unit.check "the first, before the parent has loaded anything" (run [ first ] = ("hello me all 1\n", WEXITED 0));
  Hunt_unit.check "the next begins anew" (run ~name:"you" [ first ] = ("hello you all 1\n", WEXITED 0));
  let said, status = run [ first; wrong ] in
  Hunt_unit.check_eq ~show:(Printf.sprintf "%S") "what the app raises" ~expected:"hello me all 1\nFatal error: exception Failure(\"no\")\n" ~got:said;
  Hunt_unit.check "it failed, and not because it did not fit" (status = WEXITED 2);
  let said, status = run [ folder / "missing.cmo" ] in
  Hunt_unit.check "what cannot be loaded" (Hunt_unit.contains said "missing.cmo" && does_not_fit status);
  List.iter (fun number -> ignore (run [ folder / string_of_int number ])) (List.init Fennec_parent_words.most_lists Fun.id);
  Hunt_unit.check "a list that it has forgotten is said again" (run [ first ] = ("hello me all 1\n", WEXITED 0))

let%test_unit "it is stopped, also when it does not listen, and who comes meanwhile waits for the next, also when the parent begins again [budget 6s: compiles some programs]" =
  let serve =
    {|let () = if Sys.getenv "DEAF" = "yes" then Sys.set_signal Sys.sigterm Signal_ignore
      external socket : int -> Unix.file_descr = "%identity"
      let () =
        let own = Sys.getenv "FENNEC_LISTEN_FDS" in
        let listens = socket (int_of_string (List.nth (String.split_on_char '=' own) 1)) in
        if Array.length Sys.argv > 1 then failwith "arguments";
        print_endline "up";
        while true do let visitor, _ = Unix.accept listens in ignore (Unix.write_substring visitor (Sys.getenv "NAME") 0 1); Unix.close visitor done|}
  in
  with_app [ ("package", ""); ("serve", serve) ] @@ fun t folder files ->
  let port = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in
  Unix.setsockopt port SO_REUSEPORT true;
  Unix.bind port (ADDR_INET (Unix.inet_addr_loopback, 0));
  let address = Unix.getsockname port in
  listen t ~keep:[] [ port ];
  let server ?(deaf = "no") name = let fork = fork t ~folder ~settings:[ ("NAME", name); ("DEAF", deaf) ] files in until_ t (fun () -> said fork <> ""); fork in
  let visit () = let visitor = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in Unix.connect visitor address; visitor in
  let answer visitor = let text = really_input_string (Unix.in_channel_of_descr visitor) 1 in Unix.close visitor; text in
  let a = server ~deaf:"yes" "a" in
  Hunt_unit.check "it serves" (answer (visit ()) = "a");
  stop a;
  until_ t (fun () -> status a <> None);
  Hunt_unit.check "killed" (status a = Some (WSIGNALED Sys.sigkill));
  let early = visit () in
  let b = server "b" in
  Hunt_unit.check "who came between the two" (answer early = "b");
  stop b;
  until_ t (fun () -> status b <> None);
  tell_visitors t (Some "down");
  let asks = visit () in
  ignore (Unix.write_substring asks "GET / HTTP/1.1\r\n\r\n" 0 18);
  Hunt_unit.check_eq ~show:Fun.id "who comes while there is none, and it is said why" ~expected:"down" ~got:(let from = Unix.in_channel_of_descr asks in let said = In_channel.input_all from in close_in from; said);
  tell_visitors t None;
  let b = server "b" in
  Hunt_unit.check "and then there is one again" (answer (visit ()) = "b");
  Result.get_ok (again t ~ocamlc:(ocamlc ()) ~folder:(folder / "parent") ~stubs:[] ~settings:[] []);
  Hunt_unit.check "it serves while its parent begins again" (state t = Loading && answer (visit ()) = "b");
  until_ t (fun () -> state t = Ready);
  Hunt_unit.check "and after that" (status b = None && answer (visit ()) = "b");
  stop b;
  until_ t (fun () -> status b <> None);
  Hunt_unit.check "asked to" (status b = Some (WSIGNALED Sys.sigterm));
  let early = visit () in
  ignore (server "c");
  Hunt_unit.check "the place was never closed" (answer early = "c");
  Unix.close port

let%test_unit "a change is there with the next one, for those too that have not changed, and what does not fit is not run [budget 8s: compiles some programs]" =
  let app = [ ("package", ""); ("config", "let text = \"one\"\nlet () = print_string \"config \""); ("uses", "let text () = Config.text"); ("last", "let () = print_endline (Uses.text ())") ] in
  with_app app @@ fun t folder files ->
  let compile name text =
    Out_channel.with_open_bin (folder / (name ^ ".ml")) (fun out -> output_string out text);
    if run (ocamlc ()) [ "-I"; folder; "-c"; folder / (name ^ ".ml") ] <> (WEXITED 0, "") then failwith name;
    changed t [ folder / (name ^ ".cmo") ]
  in
  let all ?(files = files) () = all_of t (fork t ~folder ~settings:[] files) and show (said, status) = said ^ (if status = Unix.WEXITED 0 then "" else " failed") in
  (* the compiler has a Config as well, and the parent has the compiler *)
  Hunt_unit.check_eq ~show "all of it" ~expected:("config one\n", WEXITED 0) ~got:(all ());
  compile "config" "let text = \"two\"\nlet () = print_string \"config \"";
  Hunt_unit.check_eq ~show "whoever uses it was not linked again" ~expected:("config two\n", WEXITED 0) ~got:(all ());
  let is_refused what (said, status) = Hunt_unit.check what (does_not_fit status && not (Hunt_unit.contains said "config ")); said in
  Hunt_unit.check "who is missing" (Hunt_unit.contains (is_refused "without one" (all ~files:(List.tl files) ())) "Uses needs Config");
  ignore (is_refused "twice" (all ~files:(List.hd files :: files) ()));
  compile "config" "let more = 1\nlet text = \"three\"";
  Hunt_unit.check "with which one" (Hunt_unit.contains (is_refused "compiled against another one" (all ())) "another Config");
  compile "uses" "let text () = Config.text";
  compile "last" "let () = print_endline (Uses.text ())";
  Hunt_unit.check_eq ~show "all compiled" ~expected:("three\n", WEXITED 0) ~got:(all ())

let%test "archives that do not load [budget 3s: compiles a program]" =
  let folder = Filename.temp_dir "fennec-forks" "" in
  let t = Result.get_ok (start ~ocamlc:(ocamlc ()) ~folder ~stubs:[] ~settings:[] [ folder / "none.cma" ]) in
  let early = fork t ~folder ~settings:[] [] in
  until_ t (fun () -> state t <> Loading);
  let is_told = match state t with Broken why -> Hunt_unit.contains why "none.cma" | _ -> false in
  close t;
  ignore (run "/bin/rm" [ "-r"; folder ]);
  is_told && status early <> None
