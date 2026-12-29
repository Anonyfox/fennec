type t = { folder : string; mutable number : int }

let page = "/app0/today"
let number t = t.number

let update t =
  t.number <- t.number + 1;
  let write name text = Fennec_dev.Scaffold.write_file (Filename.concat t.folder name) text in
  write "rate.ml" (Printf.sprintf "let now = %d\n%s" t.number (String.concat "" (List.init (t.number / 2) (Printf.sprintf "let before%d = ()\n"))));
  write "META" (Printf.sprintf "version = \"%d\"\narchive(byte) = \"rate.cma\"\narchive(native) = \"rate.cmxa\"\n" t.number);
  let run args = let line = Filename.quote_command "ocamlfind" args in if Sys.command (Printf.sprintf "cd %s && %s" (Filename.quote t.folder) line) <> 0 then failwith line in
  run [ "ocamlc"; "-a"; "-o"; "rate.cma"; "rate.ml" ];
  run [ "ocamlopt"; "-a"; "-o"; "rate.cmxa"; "rate.ml" ]

let start ~folder =
  let t = { folder = Filename.concat folder "rate"; number = 0 } in
  Fennec_dev.Scaffold.mkdir_p t.folder;
  update t;
  Unix.putenv "OCAMLPATH" (String.concat ":" (folder :: Option.to_list (Sys.getenv_opt "OCAMLPATH")));
  t

let files ~below =
  let at = Filename.concat below in
  [ (at "dune", "(library (name packages) (modules) (libraries rate))\n(library (name server_packages) (modules) (libraries str))\n\n(include .fennec/app.dune)\n");
    (at "services/only_here.ml", "let words = Str.split (Str.regexp \" +\")\nlet () = assert (words \"a b\" = [ \"a\"; \"b\" ])\n");
    (at "web/components/rated.mlx", "let make () = let more = signal 0 in <button onClick={more := !more + Rate.now}>{string_of_int (!more + Rate.now)}</button>\n");
    (at "web/apps/app0/today.mlx", "let view = <p>{string_of_int Rate.now} <Rated /></p>\n") ]
