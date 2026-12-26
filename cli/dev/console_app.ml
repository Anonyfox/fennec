(* See console_app.mli. *)

module D = Fennec_host.Dev_proto

type program = { bytecode : string; interfaces : string list }

(* A console is built in dune's own build folder, also under `fennec dev`, which has one of its own for the server: that is where
   the description of the workspace says that the interfaces are. *)
let built = "_build/default"

(* The toplevel types a phrase against the interfaces of what the app is linked from: the libraries that its console needs, those
   that they need, and so on. Not the console's engine: the compiler inside of it is nothing to talk to. *)
let interfaces workspace ~folder =
  let libraries = Hashtbl.create 256 in
  List.iter (fun library -> Hashtbl.replace libraries (Csexp.atom "uid" library) library) (Csexp.records "library" workspace);
  let rec needed_by record =
    List.concat_map
      (fun uid ->
        match Hashtbl.find_opt libraries uid with
        | None -> [] (* met before *)
        | Some library ->
          Hashtbl.remove libraries uid;
          if Csexp.atom "name" library = "fennec.console.engine" then [] else Csexp.atoms "include_dirs" library @ needed_by library)
      (Csexp.atoms "requires" record)
  in
  let here = if folder = "." then built else Filename.concat built folder in
  let is_console record =
    List.mem "console" (Csexp.atoms "names" record)
    && List.exists (fun dir -> Filename.dirname (Filename.dirname dir) = here) (Csexp.atoms "include_dirs" record)
  in
  Option.map needed_by (List.find_opt is_console (Csexp.records "executables" workspace))

let%test "a phrase is typed against the libraries of its own app, installed ones too, and not against the engine" =
  let record fields = Csexp.List (List.map (fun (name, value) -> Csexp.(List [ Atom name; value ])) fields) in
  let atoms names = Csexp.List (List.map (fun name -> Csexp.Atom name) names) in
  let kind name fields = Csexp.(List [ Atom name; record fields ]) in
  let library name ~at requires =
    kind "library" [ ("name", Atom name); ("uid", Atom ("u:" ^ name)); ("requires", atoms (List.map (( ^ ) "u:") requires)); ("include_dirs", atoms [ at ]) ]
  in
  let console folder requires =
    kind "executables"
      [ ("names", atoms [ "console" ]); ("requires", atoms (List.map (( ^ ) "u:") requires));
        ("include_dirs", atoms [ "_build/default" ^ folder ^ "/.console.eobjs/byte" ]) ]
  in
  let workspace =
    Csexp.List
      [ console "/blog" [ "blog_server"; "fennec.console.engine" ]; console "" [ "paw"; "fennec.console.engine" ];
        library "blog_server" ~at:"_build/default/blog/.objs" [ "fennec" ]; library "shop_server" ~at:"_build/default/shop/.objs" [];
        library "fennec" ~at:"/opam/lib/fennec" [ "paw" ]; library "paw" ~at:"/opam/lib/paw" [];
        library "fennec.console.engine" ~at:"/opam/lib/fennec/console/engine" [ "fennec"; "compiler-libs" ];
        library "compiler-libs" ~at:"/opam/lib/ocaml/compiler-libs" [] ]
  in
  interfaces workspace ~folder:"blog" = Some [ "_build/default/blog/.objs"; "/opam/lib/fennec"; "/opam/lib/paw" ]
  && interfaces workspace ~folder:"." = Some [ "/opam/lib/paw" ] && interfaces workspace ~folder:"chat" = None

let build ~root ~folder workspace =
  let target = Filename.concat folder "console.bc" and absolute dir = if Filename.is_relative dir then Filename.concat root dir else dir in
  match interfaces workspace ~folder with
  | None ->
    Error
      (Printf.sprintf
         "%s is not built here: the app needs a `console` target (a scaffold has one):\n\
         \  (rule (target console.ml) (action (with-stdout-to console.ml (echo \"let () = Fennec.console_run ()\\n\"))))\n\
         \  (executable (name console) (modes byte) (modules console) (link_flags (-linkall))\n\
         \   (libraries <your server's libraries> fennec.console.engine))"
         target)
  | Some interfaces ->
    let build = Build_dir.in_turn ~context:(absolute built) ~worked:Command.succeeded (fun () -> Command.run [ "dune"; "build"; "--root"; root; target ]) in
    if Command.succeeded build then Ok { bytecode = absolute (Filename.concat built target); interfaces = List.map absolute interfaces }
    else Error (String.trim build.err)

type t = { pid : int; socket : string; log : string }

let patience = 60.

let answers socket =
  let fd = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Fun.protect
    ~finally:(fun () -> Unix.close fd)
    (fun () -> match Unix.connect fd (Unix.ADDR_UNIX socket) with () -> true | exception Unix.Unix_error _ -> false)

let remove file = try Sys.remove file with Sys_error _ -> ()

let stop t =
  (try Unix.kill t.pid Sys.sigterm with Unix.Unix_error _ -> ());
  List.iter remove [ t.socket; t.log ]

let wait t = try ignore (Unix.waitpid [] t.pid) with Unix.Unix_error _ -> ()

let start ?database ?(settings = []) { bytecode; interfaces } ~socket =
  let log = Fennec_console.Paths.log ~socket in
  List.iter remove [ socket; log ];
  let out = Unix.openfile log [ Unix.O_WRONLY; Unix.O_APPEND; Unix.O_CREAT; Unix.O_EXCL ] 0o600 in
  let nothing = Unix.openfile "/dev/null" [ Unix.O_RDONLY ] 0 in
  let env =
    Command.environment
      ([ (D.env_console_sock, socket);
         (D.env_console_interfaces, String.concat ":" interfaces);
         (D.env_dev_parent, string_of_int (Unix.getpid ())) (* it ends when we are gone *);
         (D.env_mode, "development") ]
       @ Option.to_list (Option.map (fun address -> ("MONGO_URL", address)) database)
       @ settings (* of two the first counts *))
  in
  let interpreter, argv = Artifact.command_of bytecode in
  let pid = Unix.create_process_env interpreter argv env nothing out out in
  List.iter Unix.close [ out; nothing ];
  let t = { pid; socket; log } in
  Ending.add (fun () -> stop t);
  let until = Unix.gettimeofday () +. patience in
  let rec up () =
    answers socket
    || Unix.gettimeofday () < until
       && (match Unix.waitpid [ Unix.WNOHANG ] pid with 0, _ -> Command.sleep 0.01; up () | _ | (exception Unix.Unix_error _) -> false)
  in
  if up () then Ok t
  else begin
    let said = In_channel.with_open_bin log In_channel.input_all in
    stop t;
    Error (String.trim said)
  end

let%test "bytecode need be no program of its own: it is started through its interpreter [budget 500ms: starts a shell]" =
  let program = Filename.temp_file "fennec-console" ".bc" in
  Out_channel.with_open_bin program (fun file -> Out_channel.output_string file "#!/bin/sh\necho the app says why\n");
  let ended = start { bytecode = program; interfaces = [] } ~socket:(program ^ ".sock") in
  Sys.remove program;
  ended = Error "the app says why"
