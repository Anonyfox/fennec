(* See standing.mli. *)

type program = { copies : Fur_copies.t; was : float * int }
type t = {
  folder : string option; (* for what is made here *)
  programs : (string, program) Hashtbl.t; (* by their whole paths *)
  ways : (string, program) Hashtbl.t; (* the same by any path that somebody has said *)
  mutable that_names : string option; (* the one that is asked instead of ocamldep *)
  made : (string, Fennec_carried.t) Hashtbl.t; (* what stands by for a compiler, once it is compiled itself *)
}

let not_listed = "FENNEC_NOT_LISTED"
let names = "FENNEC_NAMES"

let create ?folder () = { folder; programs = Hashtbl.create 4; ways = Hashtbl.create 4; that_names = None; made = Hashtbl.create 2 }
let stamp file = match Unix.stat file with { st_mtime; st_ino; _ } -> (st_mtime, st_ino) | exception Unix.Unix_error _ -> (0., 0)

(* as many words as a call of dune's may have *)
let room = 48

let kind path = match Filename.remove_extension (Filename.basename path) with "fur" -> `Fur | "ppx" -> `Ppx | "ocamldep" -> `Ocamldep | "ocamlc" -> `Compiler | "js_of_ocaml" -> `Scripts | _ -> `Other

let standing t path =
  let now = stamp path in
  match Hashtbl.find_opt t.ways path with
  | Some { copies; was } when was = now -> copies
  | _ ->
    (* both sides of an app come to it by ways of their own *)
    let whole = try Unix.realpath path with Unix.Unix_error _ -> path in
    let start () =
      let words = if kind whole = `Ppx then "-copies" :: List.init room (Fun.const "-nothing") else [ "copies" ] in
      { copies = Fur_copies.start (whole :: words); was = now }
    in
    let program =
      match Hashtbl.find_opt t.programs whole with
      | Some program when program.was = now -> program
      | before -> Option.iter (fun { copies; _ } -> Fur_copies.close copies) before; start ()
    in
    Hashtbl.replace t.programs whole program;
    Hashtbl.replace t.ways path program;
    program.copies

(* The one of OCaml's own two compilers that makes fast programs has to be there. Where it is not, or this is another OCaml than it is written for, each file has a compiler of its own as ever. *)
let native_beside path =
  let folder = Filename.dirname path in
  List.find_opt Sys.file_exists [ Filename.concat folder "ocamlopt.opt"; Filename.concat folder "ocamlopt" ]

let common = [ "-I"; "+unix"; "-I"; "+compiler-libs"; "unix.cmxa"; "ocamlcommon.cmxa"; "ocamlbytecomp.cmxa" ]

let compiler ~folder path =
  let native = Option.value (native_beside path) ~default:"ocamlopt" in
  Fennec_carried.begin_ ~compiler:native ~folder ~into:"fennec_compiler.exe" [ ("fur_copies.ml", Carried_programs.copies); ("fennec_compiler.ml", Carried_programs.compiler); ("fennec_folder.c", Carried_programs.folder) ] common

(* js_of_ocaml is a program and a library, and the packages that this one needs lie beside it, as opam has them. *)
let scripts ~folder path =
  let whole = Unix.realpath path in
  let packages = Filename.concat (Filename.dirname (Filename.dirname whole)) "lib" in
  let native = Option.value (native_beside whole) ~default:"ocamlopt" in
  let time, number = stamp whole in
  let folders = [ "menhirLib"; "gen"; "sedlex"; "yojson"; "ocaml-compiler-libs/common"; "ocaml-compiler-libs/bytecomp"; "js_of_ocaml-compiler"; "js_of_ocaml-compiler/runtime-files" ] in
  let archives = [ "menhirLib"; "gen"; "sedlex"; "yojson"; "ocaml_common"; "ocaml_bytecomp"; "js_of_ocaml_compiler"; "js_of_ocaml_compiler_runtime_files" ] in
  Fennec_carried.begin_ ~compiler:native ~folder ~of_:(Printf.sprintf "%h %d" time number) ~into:"fennec_scripts.exe"
    [ ("fur_copies.ml", Carried_programs.copies); ("fennec_scripts.ml", Carried_programs.scripts) ]
    (List.concat_map (fun folder -> [ "-I"; Filename.concat packages folder ]) folders @ common @ List.map (fun name -> name ^ ".cmxa") archives)

let state t make path =
  match (t.folder, Hashtbl.find_opt t.made path) with
  | None, _ -> `Wrong "there is no folder for it"
  | Some _, Some made -> Fennec_carried.state made
  | Some folder, None -> let made = make ~folder path in Hashtbl.replace t.made path made; Fennec_carried.state made

let begin_ t path =
  match kind path with
  | `Fur -> ignore (standing t path)
  | `Ppx -> ignore (standing t path); if t.that_names = None then t.that_names <- Some path
  | `Compiler -> ignore (state t compiler path)
  | `Scripts -> ignore (state t scripts path)
  | `Ocamldep | `Other -> ()

let call t ~folder ~settings ?output words =
  match words with
  | [] -> None
  | program :: rest ->
    let whole = if Filename.is_relative program then Filename.concat folder program else program in
    let output = Option.map (fun file -> if Filename.is_relative file then Filename.concat folder file else file) output in
    let made_of make = match state t make whole with `Made made -> Fur_copies.call (standing t made) ~folder ~settings ?output words | `Making | `Wrong _ -> None in
    let ask path words = Fur_copies.call (standing t path) ~folder ~settings ?output words in
    match (kind program, t.that_names) with
    | `Fur, _ -> ask whole rest
    | `Ppx, _ -> ask whole (Filename.basename program :: rest)
    | `Compiler, _ when List.mem "-c" rest || List.mem "-about" rest -> made_of compiler
    | `Scripts, _ when List.exists (fun word -> Filename.extension word = ".cmo") rest -> made_of scripts
    | `Ocamldep, Some ppx -> ask ppx ("ocamldep" :: rest)
    | (`Ocamldep | `Compiler | `Scripts | `Other), _ -> None

let close t =
  Hashtbl.iter (fun _ made -> Fennec_carried.stop made) t.made;
  Hashtbl.iter (fun _ { copies; _ } -> Fur_copies.close copies) t.programs;
  List.iter Hashtbl.reset [ t.programs; t.ways ]

(* one after another, as [ocamlc] itself says it and as the copies do, in folders of their own *)
let%test_unit "the compiler that stands by makes the same files and says the same [budget 6s: compiles a compiler and some programs]" =
  let path = let from = Unix.open_process_in "command -v ocamlc.opt" in Fun.protect ~finally:(fun () -> ignore (Unix.close_process_in from)) (fun () -> String.trim (In_channel.input_all from)) in
  let files = [ ("package/result.ml", "let of_the_package = 1"); ("others/paid.ml", "let by = 2"); ("card.ml", "type t = { name : string }\nlet one = { name = \"a\" }"); ("page.ml", "let name = Card.one.name\nlet x = Result.of_the_package + Paid.by") ] in
  let wrong = [ ("types.ml", "let x : int = Card.one"); ("name.ml", "let x = Cart.one"); ("package.ml", "let x = Resul.of_the_package"); ("syntax.ml", "let let"); ("unused.ml", "let f x = 1") ] in
  Hunt_unit.with_files (List.concat_map (fun side -> List.map (fun (name, text) -> (side ^ "/" ^ name, text)) (files @ wrong)) [ "alone"; "copies" ]) @@ fun folder ->
  let folder = Unix.realpath folder in
  let ( / ) = Filename.concat in
  let t = create ~folder:(folder / "programs") () in
  Fun.protect ~finally:(fun () -> close t) @@ fun () ->
  begin_ t path;
  let rec made () = match state t compiler path with `Making -> Unix.sleepf 0.02; made () | `Made _ -> true | `Wrong why -> prerr_endline why; false in
  Hunt_unit.check "it is made" (made ());
  let words side file = [ path; "-short-paths"; "-w"; "+27"; "-I"; folder / side / "package"; "-I"; folder / side / "others"; "-c"; file ] in
  let alone file =
    let said = folder / "said" in
    let code = Sys.command (Printf.sprintf "cd %s && %s" (Filename.quote (folder / "alone")) (Filename.quote_command path ~stderr:said (List.tl (words "alone" file)))) in
    (code, In_channel.with_open_bin said In_channel.input_all)
  in
  let ask ?(settings = []) words =
    let line = Option.get (call t ~folder:(folder / "copies") ~settings words) in
    match Fur_copies.ending (In_channel.input_all (Unix.in_channel_of_descr line)) with Some ending -> (ending.code, ending.said) | None -> failwith "it does not answer"
  in
  let copy file = ask (words "copies" file) in
  let show (code, said) = string_of_int code ^ " " ^ said in
  let same file = Hunt_unit.check_eq ~show file ~expected:(alone file) ~got:(copy file) in
  let same_made name = List.iter (fun ending -> Hunt_unit.check (name ^ ending) (let read side = In_channel.with_open_bin (folder / side / (name ^ ending)) In_channel.input_all in read "alone" = read "copies")) [ ".cmi"; ".cmo" ] in
  List.iter (fun (file, _) -> same file) files;
  List.iter (fun (file, _) -> same_made (Filename.remove_extension file)) files;
  (* what was read for one is there for the next ones, but only as long as it is that *)
  List.iter (fun _ -> List.iter (fun (file, _) -> same file) wrong) [ 1; 2; 3 ];
  List.iter (fun side -> Out_channel.with_open_bin (folder / side / "card.ml") (fun out -> output_string out "type t = { name : int; more : int }\nlet one = { name = 1; more = 2 }")) [ "alone"; "copies" ];
  List.iter same [ "card.ml"; "page.ml"; "types.ml" ];
  List.iter same_made [ "card"; "page" ];
  (* a folder that is only looked into for the modules that are meant: they are found there first, and in the others as ever *)
  let not_listed = ask ~settings:[ (not_listed, "package\nothers") ] [ path; "-short-paths"; "-w"; "+27"; "-I"; "package"; "-I"; "others"; "-c"; "page.ml" ] in
  Hunt_unit.check_eq ~show "a folder that is not listed" ~expected:(alone "page.ml") ~got:not_listed;
  same_made "page";
  (* what one that uses these is told: with the file that was made, and of several at once *)
  let texts = [ "type t = One of int | Two of { x : int }\nlet a = 1"; "type t = { y : int }\nmodule M = struct type t = A let b = 2 end\nlet a = M.A"; "let c = 3\nmodule type S = sig type t = B val x : t end" ] in
  let some = List.mapi (fun i text -> (Printf.sprintf "face%d" i, text)) texts in
  let put before = List.iter (fun (name, text) -> Out_channel.with_open_bin (folder / "copies" / (name ^ ".ml")) (fun out -> output_string out (before ^ text)); ignore (ask (words "copies" (name ^ ".ml") @ [ "-o"; name ^ ".cmo" ]))) some in
  let beside () = List.concat_map (fun (name, _) -> Readers.of_text (In_channel.with_open_bin (folder / "copies" / (name ^ ".about")) In_channel.input_all)) some in
  let asked names = Readers.of_text (snd (ask ([ path; "-about" ] @ List.map (fun name -> name ^ ".cmi") names))) in
  let names = List.map fst some in
  put "";
  let was = beside () in
  Hunt_unit.check "at once" (asked names = was && asked (List.rev names) = List.rev was);
  (* numbers that OCaml gives go up with what stands before, and nobody else sees them *)
  put "let inside = let f x = let y = x in y in f 1;;\n";
  let more = beside () in
  Hunt_unit.check "one name more is another face" (List.for_all2 (fun (a : Readers.about) (b : Readers.about) -> a.face <> b.face) was more);
  put "let () = let f x = let y = x in y in ignore (f 1);;\n";
  Hunt_unit.check "nothing that others see" (beside () = was)

let%test_unit "js_of_ocaml that stands by makes the same script, and leaves what it is not written for to the one that is started [budget 8s: compiles a compiler]" =
  let path name = let from = Unix.open_process_in ("command -v " ^ name) in Fun.protect ~finally:(fun () -> ignore (Unix.close_process_in from)) (fun () -> String.trim (In_channel.input_all from)) in
  let js = path "js_of_ocaml" in
  Hunt_unit.with_files [ ("card.ml", "let twice f x = f (f x)\nlet names = [ \"a\"; \"b\" ]"); ("page.ml", "let x = Card.twice succ (List.length Card.names)\nlet () = print_int x") ] @@ fun folder ->
  let folder = Unix.realpath folder in
  let ( / ) = Filename.concat in
  let run words = Hunt_unit.check (String.concat " " words) (Sys.command (Printf.sprintf "cd %s && %s" (Filename.quote folder) (Filename.quote_command (List.hd words) (List.tl words))) = 0) in
  run [ path "ocamlc"; "-c"; "card.ml"; "page.ml" ];
  let t = create ~folder:(folder / "programs") () in
  Fun.protect ~finally:(fun () -> close t) @@ fun () ->
  begin_ t js;
  let rec made () = match state t scripts js with `Making -> Unix.sleepf 0.02; made () | `Made _ -> true | `Wrong why -> prerr_endline why; false in
  Hunt_unit.check "it is made" (made ());
  let ask words = Fur_copies.ending (In_channel.input_all (Unix.in_channel_of_descr (Option.get (call t ~folder ~settings:[] words)))) in
  let words ?(more = []) shapes name into = [ js; "--no-source-map" ] @ more @ List.concat_map (fun file -> [ "--load-shape"; file ]) shapes @ [ "-o"; into; name ^ ".cmo" ] in
  let read file = In_channel.with_open_bin (folder / file) In_channel.input_all in
  let same (shapes, name) =
    run (words shapes name (name ^ ".alone.js"));
    Hunt_unit.check name (Option.fold ~none:false ~some:(fun (ending : Fur_copies.ending) -> ending.code = 0) (ask (words shapes name (name ^ ".js"))) && read (name ^ ".js") = read (name ^ ".alone.js"))
  in
  (* the second time its shapes are remembered *)
  List.iter same [ ([], "card"); ([ "card.js" ], "page"); ([ "card.js" ], "page") ];
  Hunt_unit.check "with another word" (ask (words ~more:[ "--pretty" ] [] "card" "other.js") = None && not (Sys.file_exists (folder / "other.js")))
