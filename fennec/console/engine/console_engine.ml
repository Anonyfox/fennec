(* See console_engine.mli. The in-server REPL eval host.

   This module hosts the OCaml bytecode toplevel ([Toploop]) inside the running app server. Because the
   dev server is linked with -linkall, [Toploop.execute_phrase] resolves the server's OWN linked modules
   against their live runtime symbols — so a typed-in [Pulse.find Task.collection q] runs on the live Eio
   loop and hits the live burrow, exactly like the app. This is the local half of the `iex -S mix
   phx.server` model; no second process, no reloaded copy, no parallel build.

   It registers itself through {!Fennec.set_console_hook} so fennec's core never names [compiler-libs];
   the prod native build links neither this module nor the compiler. *)

module P = Console_protocol

(* ── the toplevel: initialise once, against this exe's linked modules ─────────────────────────────── *)

(* Where the compiled interfaces (.cmi) of what this program is linked from lie. The code is all here
   already (-linkall); they are what a phrase is typed against. Whoever starts the console has asked dune. *)
let interfaces () =
  String.split_on_char ':' (Option.value (Sys.getenv_opt Fennec_host.Dev_proto.env_console_interfaces) ~default:"") |> List.filter (( <> ) "")

let initialised = ref false

(* a phrase that never lets anything else run hears of nothing but a signal; outside of one, it would hit the scheduler *)
let evaluating = ref None

(* Any thread can be the one that hears of it. That passes it on then: while it is in here the signal cannot come to it again, and so it comes to another one. *)
let hear_sigint _ =
  match !evaluating with
  | Some thread when thread = Thread.id (Thread.self ()) -> raise Sys.Break
  | Some _ -> Unix.kill (Unix.getpid ()) Sys.sigint; Thread.yield ()
  | None -> ()

let break_on_sigint () = Sys.set_signal Sys.sigint (Sys.Signal_handle hear_sigint)

let init_toplevel () =
  if not !initialised then begin
    initialised := true;
    Sys.interactive := true;
    break_on_sigint ();
    Topeval.init ();            (* register THIS exe's linked globals (needs the server's -linkall) *)
    Compmisc.init_path ();
    Toploop.initialize_toplevel_env ();
    Toploop.set_paths ();
    List.iter (fun d -> try Topdirs.dir_directory d with _ -> ()) (interfaces ())
  end

(* ── the app's own DX at the prompt ─────────────────────────────────────────────────────────────────

   A phrase is expanded by the SAME rules the app's source went through — the query DSL ([%q] [%fields]
   [%sort] [%set] [%index]) and the [@@deriving model] / [@@deriving collection] derivers — in-process,
   through ppxlib, before it is typed. So [Deal.where Deal.([%q owner = me])] reads at the prompt exactly
   as in the app. (.mlx sugar is the .mlx dialect's own, not OCaml's; it has no place at a prompt.) *)
let () =
  ignore Collection_deriver.deriver;
  Ppxlib.Driver.register_transformation "fennec_console" ~rules:Burrow_ppx_rules.Queries.rules

let expand : Parsetree.toplevel_phrase -> Parsetree.toplevel_phrase = function
  | Ptop_def str ->
    let open Ppxlib_ast.Selected_ast in
    Ptop_def (To_ocaml.copy_structure (Ppxlib.Driver.map_structure (Of_ocaml.copy_structure str)))
  | directive -> directive

(* ── evaluate one phrase, capturing its result/type/errors ───────────────────────────────────────── *)

(* The toplevel's own #use writes into the process's output, knows no [%q], and says nothing of a failure. *)
let rec execute fmt : Parsetree.toplevel_phrase -> bool = function
  | Ptop_dir { pdir_name = { txt = "use"; _ }; pdir_arg = Some { pdira_desc = Pdir_string file; _ }; _ } ->
    let lexbuf = Lexing.from_string (In_channel.with_open_bin file In_channel.input_all) in
    Location.init lexbuf file;
    Lexer.skip_hash_bang lexbuf;
    List.for_all (execute fmt) (!Toploop.parse_use_file lexbuf)
  | phrase -> Toploop.execute_phrase true fmt (expand phrase)

(* The toplevel writes the result line ([- : t = v]) and type errors to the formatter we pass. What the
   phrase itself prints ([print_*], and the toplevel's own [#show] and [#help]) goes to the process's
   output like all that the app says; the driver reads it there while the phrase still runs. It is all
   there before the result is. Returns the rendered output and whether it was an error. *)
let eval ?(columns = 80) (src : string) : string * bool =
  let buf = Buffer.create 256 in
  let fmt = Format.formatter_of_buffer buf in
  List.iter (fun formatter -> Format.pp_set_margin formatter columns) [ fmt; Format.std_formatter ];
  let is_error = ref false in
  let src = String.trim src in
  let src = if src = "" then ";;" else if Filename.check_suffix src ";;" then src else src ^ ";;" in
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "//console";
  evaluating := Some (Thread.id (Thread.self ()));
  Fun.protect ~finally:(fun () -> evaluating := None) (fun () ->
   try
     let rec run () = match !Toploop.parse_toplevel_phrase lexbuf with exception End_of_file -> () | phrase -> if execute fmt phrase then run () else is_error := true in
     run ()
   with
   | Eio.Cancel.Cancelled _ as e -> raise e (* let Eio unwind a cancelled eval *)
   | Sys.Break -> is_error := true; Format.fprintf fmt "Interrupted.@."
   | e ->
     is_error := true;
     (try Location.report_exception fmt e with _ -> Format.fprintf fmt "%s@." (Printexc.to_string e)));
  List.iter (fun formatter -> Format.pp_print_flush formatter ()) [ fmt; Format.std_formatter; Format.err_formatter ];
  flush_all ();
  (String.trim (Buffer.contents buf), !is_error)

let%test "eval of a stdlib phrase captures the result line" =
  init_toplevel ();
  let text, is_error = eval "1 + 1" in
  (not is_error) && Hunt_unit.contains text "2"

let%test "the query DSL reads at the prompt as in the app: [%q] expands before the phrase is typed" =
  init_toplevel ();
  let text, is_error =
    eval
      {|let module Fields = struct let owner = "owner" let size = "size" end in
        let module Burrow_sift = struct
          module Filter = struct let eq f v = f ^ "=" ^ v let gt f v = f ^ ">" ^ v let all l = String.concat " & " l end
        end in
        [%q owner = "kit" && size > "3"]|}
  in
  (not is_error) && Hunt_unit.contains text {|"owner=kit & size>3"|}

let%test "eval of a type error reports it as an error, not a crash" =
  init_toplevel ();
  let _text, is_error = eval "1 + true" in
  is_error

let%test "a file is evaluated like what is typed: [%q], results, and the first mistake in it ends it" =
  init_toplevel ();
  let use text =
    let file = Filename.temp_file "fennec" ".ml" in
    Out_channel.with_open_bin file (fun out -> Out_channel.output_string out text);
    let said = eval (Printf.sprintf "#use %S" file) in
    Sys.remove file;
    said
  in
  let fine, failed = use "let used = 6\nlet _ = used * 7" and text, is_error = use "let a = 1;;\nfailwith \"no\";;\nlet never = 2" in
  Hunt_unit.contains fine "= 42" && (not failed) && is_error && Hunt_unit.contains text "no" && (not (Hunt_unit.contains text "never"))
  && snd (eval {|#use "/there/is/none.ml"|})

let%test "after a phrase that failed none of those behind it runs" =
  init_toplevel ();
  let text, is_error = eval "failwith \"no\";; 6 * 7" in
  is_error && not (Hunt_unit.contains text "42")

let%test "a result is as wide as the terminal" =
  init_toplevel ();
  let lines columns = List.length (String.split_on_char '\n' (fst (eval ~columns "List.init 40 Fun.id"))) in
  lines 200 = 1 && lines 40 > 3

let%test "a phrase that never ends is ended by a signal, which hurts nobody else [budget 1000ms: it waits for the timer]" =
  init_toplevel ();
  let us = Unix.getpid () in
  Unix.kill us Sys.sigint;
  let is_ended_by send =
    let from_outside = Thread.create (fun () -> Thread.delay 0.05; send ()) () in
    let ended = eval "while true do () done" in
    Thread.join from_outside;
    ended = ("Interrupted.", true)
  in
  (* the system chooses who hears of it, and here that is another thread *)
  let heard_by_another () = ignore (Thread.sigmask SIG_BLOCK [ Sys.sigint ]); hear_sigint Sys.sigint in
  is_ended_by (fun () -> Unix.kill us Sys.sigint) && is_ended_by heard_by_another

(* ── completion: enumerate the toplevel typing environment ───────────────────────────────────────── *)

let longident_of_string s =
  match String.split_on_char '.' s with
  | [] -> None
  | first :: rest ->
    (* OCaml 5.4's [Ldot]/[Lapply] carry located sub-parts; wrap with no-loc *)
    Some
      (List.fold_left
         (fun acc part -> Longident.Ldot (Location.mknoloc acc, Location.mknoloc part))
         (Longident.Lident first) rest)

let starts_with s p = String.length s >= String.length p && String.sub s 0 (String.length p) = p

(* completions for [prefix]: split at the last '.', look up the module path (if any), keep value /
   module / constructor names that begin with the leaf. Best-effort — any compiler-API hiccup yields []. *)
let complete (prefix : string) : string list =
  try
    let modpath, leaf =
      match String.rindex_opt prefix '.' with
      | Some i -> (longident_of_string (String.sub prefix 0 i), String.sub prefix (i + 1) (String.length prefix - i - 1))
      | None -> (None, prefix)
    in
    let env = !Toploop.toplevel_env in
    let acc = ref [] in
    let keep name = if starts_with name leaf && name <> "" then acc := name :: !acc in
    Env.fold_values (fun name _ _ () -> keep name) modpath env ();
    Env.fold_modules (fun name _ _ () -> keep name) modpath env ();
    List.sort_uniq compare !acc
  with _ -> []

(* ── the boot preamble: a ready-to-use environment ───────────────────────────────────────────────── *)

(* The modules opened so a phrase reads bare [Bson]/[Conn]/[Pulse]/… like app code: those that could be. The driver greets
   with them. *)
let opened = ref []

(* Custom toplevel printers for framework types whose default rendering is just [<abstr>]. Each type's
   [pp] lives next to it (annotated [@@ocaml.toplevel_printer], so it also serves `dune utop`); here we
   install them into THIS toplevel, because a [-linkall]'d linked library is not auto-scanned for the
   attribute the way an `ocamlfind`-loaded one is. A path that doesn't resolve — its library simply isn't
   linked into this app — is ignored (the eval error is swallowed). Add a type by adding its [pp] path. *)
let printers = [ "Paw.Conn.pp"; "Burrow_core.Shell.pp" ]

let run_preamble () =
  opened := List.filter (fun m -> not (snd (eval ("open " ^ m)))) [ "Fennec_names"; "Fennec"; "Paw" ];
  List.iter (fun p -> ignore (eval ("#install_printer " ^ p))) printers

(* ── the protocol server: one connection = one REPL session ──────────────────────────────────────── *)

let backend_label () =
  match Sys.getenv_opt "MONGO_URL" with Some u when String.trim u <> "" -> u | _ -> ":memory:"

let banner () : P.banner = { pid = Unix.getpid (); backend = backend_label (); opened = !opened }

(* One phrase at a time, whichever session it is from: they share one toplevel, with one environment. *)
let toplevel = Eio.Semaphore.make 1

let one_at_a_time f =
  Eio.Semaphore.acquire toplevel;
  Fun.protect ~finally:(fun () -> Eio.Semaphore.release toplevel) f

(* serialise writes (the eval fiber and the reader fiber both reply) so frames never interleave *)
let handle_connection ~sw flow =
  let write_mutex = Eio.Mutex.create () in
  let write (r : P.reply) =
    Eio.Mutex.use_rw ~protect:true write_mutex (fun () -> Eio.Flow.copy_string (P.frame_reply r) flow)
  in
  (* one eval may be in flight; remember how to cancel it for a [Cancel] frame *)
  let current : (int * (unit -> unit)) option ref = ref None and columns = ref 80 in
  let reader = P.Reader.for_requests () in
  let chunk = Cstruct.create 4096 in
  (* read → feed → drain complete frames; dispatch each. The reader fiber NEVER blocks on an eval (evals
     are forked), so a [Cancel] arriving mid-eval is read and acted on immediately. *)
  let dispatch (req : P.request) =
    match req with
    | P.Hello { cols } -> columns := cols; write (P.Banner (banner ()))
    | P.Complete { id; prefix } -> write (P.Completions { id; items = complete prefix })
    | P.Cancel { id } -> (match !current with Some (cid, cancel) when cid = id -> cancel () | _ -> ())
    | P.Eval { id; phrase } ->
      (* a phrase ends with the session it belongs to *)
      Eio.Fiber.fork_daemon ~sw (fun () ->
          let text, is_error =
            try
              Eio.Switch.run (fun esw ->
                  current := Some (id, fun () -> Eio.Switch.fail esw Exit);
                  Fun.protect ~finally:(fun () -> current := None) (fun () -> one_at_a_time (fun () -> eval ~columns:!columns phrase)))
            with Eio.Cancel.Cancelled _ | Exit -> ("Interrupted.", true)
          in
          if text <> "" then write (P.Output { id; text; is_error });
          write (P.Done { id });
          `Stop_daemon)
  in
  let rec pump () =
    match P.Reader.next reader with
    | Some req -> dispatch req; pump ()
    | None -> (
      match Eio.Flow.single_read flow chunk with
      | exception End_of_file -> () (* client disconnected — end this session *)
      | exception _ -> ()
      | n ->
        P.Reader.feed reader (Cstruct.to_string (Cstruct.sub chunk 0 n));
        pump ())
  in
  pump ()

(* ── start: the dev hook fennec invokes (only when a socket path is provided) ─────────────────────── *)

(* When the program ends, its socket and its log go with it, also if the one who started it was killed and can remove nothing. Another
   console may have taken their place by then: only those that are ours. *)
let leave_nothing socket =
  let file stat = match stat () with { Unix.st_dev; st_ino; _ } -> Some (st_dev, st_ino) | exception Unix.Unix_error _ -> None in
  let at path () = Unix.lstat path in
  let log = Filename.remove_extension socket ^ ".log" and listens = file (at socket) in
  let remove path ours = if ours <> None && file (at path) = ours then try Unix.unlink path with Unix.Unix_error _ -> () in
  at_exit (fun () -> remove socket listens; remove log (file (fun () -> Unix.fstat Unix.stderr)))

let start : Fennec.console_start =
 fun ~sw ~net ~sleep:_ ~endpoints ->
  ignore endpoints;
  match Sys.getenv_opt Fennec_host.Dev_proto.env_console_sock with
  | None | Some "" -> () (* no socket requested → stay idle (a plain `dune exec` server has no console) *)
  | Some path ->
    init_toplevel ();
    run_preamble ();
    (* whoever asked for a console waits for it: if it cannot listen, the program ends and says why *)
    let socket = Eio.Net.listen ~sw ~backlog:4 ~reuse_addr:true net (`Unix path) in
    leave_nothing path;
    Eio.Fiber.fork_daemon ~sw (fun () ->
        Eio.Net.run_server socket
          (fun flow _addr -> Eio.Switch.run (fun csw -> handle_connection ~sw:csw flow))
          ~on_error:(fun e -> Printf.eprintf "fennec console: a session ended on %s\n%!" (Printexc.to_string e)))

(* register with fennec at module-load time. Because the dev server links this lib (with -linkall), this
   side effect runs at startup and [Fennec.serve] finds the hook; the prod build links nothing here. *)
let () = Fennec.set_console_hook start
