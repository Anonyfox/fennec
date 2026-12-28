(* What makes JavaScript of a compiled module, started once. It is js_of_ocaml with its own library and a main program for this one use, so what comes out is the same to the byte. A small module takes it a few
   milliseconds. All the rest of the forty goes into starting, into reading its runtime and into the shapes of what the packages have, and that is in memory here for all copies.

   It knows neither Fennec nor any app. [fennec] carries this text and has it compiled where the app is. What it is not written for is done by js_of_ocaml itself, and so is everything where there is a version of it
   with another library. *)

open Js_of_ocaml_compiler
module Names = Stdlib.StringSet

(* ---- the call ---- *)

exception Not_for_me

type call = { shapes : string list; into : string; from : string }

let rec read_call call = function
  | "--load-shape" :: file :: rest -> read_call { call with shapes = file :: call.shapes } rest
  | "-o" :: into :: rest -> read_call { call with into } rest
  | "--no-source-map" :: rest -> read_call call rest
  (* it is without one whatever else is said of it *)
  | "--source-map-inline" :: rest when List.mem "--no-source-map" rest -> read_call call rest
  | file :: rest when Filename.extension file = ".cmo" && call.from = "" -> read_call { call with from = file } rest
  | [] when call.from <> "" && call.into <> "" -> { call with shapes = List.rev call.shapes }
  | _ -> raise Not_for_me

(* ---- what is known of the modules that one uses ---- *)

type stamp = float * int * int

let stamp file = let it = Unix.stat file in (it.st_mtime, it.st_ino, it.st_size)
let known : (string, stamp * (string, string) Hashtbl.t) Hashtbl.t = Hashtbl.create 64
let mark = "//# shape: "

let read_shapes file =
  let all = Hashtbl.create 64 in
  let one line =
    if String.starts_with ~prefix:mark line then
      let from = String.length mark in
      match String.index_from_opt line from ':' with
      | Some at -> Hashtbl.replace all (String.sub line from (at - from)) (String.sub line (at + 1) (String.length line - at - 1))
      | None -> ()
  in
  In_channel.with_open_bin file (fun from -> let rec go () = match In_channel.input_line from with Some line -> one line; go () | None -> () in go ());
  all

let shapes_of to_all file =
  match Hashtbl.find_opt known file with
  | Some (was, all) when was = stamp file -> all
  | _ ->
    let line = file ^ "\n" in
    (* so much at once stays in one piece *)
    if String.length line <= 512 then (try ignore (Unix.write_substring to_all line 0 (String.length line)) with Unix.Unix_error _ -> ());
    read_shapes file

(* for all copies to come *)
let take news =
  let piece = Bytes.create 65536 in
  let one file =
    let now = stamp file in
    if (match Hashtbl.find_opt known file with Some (was, _) -> was <> now | None -> true) then
      let all = read_shapes file in
      (* it can have become another one meanwhile *)
      if stamp file = now then Hashtbl.replace known file (now, all)
  in
  List.iter (fun file -> try one file with _ -> ()) (String.split_on_char '\n' (Bytes.sub_string piece 0 (Unix.read news piece 0 65536)));
  Gc.minor ()

(* ---- one module, as js_of_ocaml does it ---- *)

let compile to_all { shapes; into; from } =
  In_channel.with_open_bin from @@ fun file ->
  let unit = match Parse_bytecode.from_channel file with `Cmo unit -> unit | `Cma _ | `Exe -> raise Not_for_me in
  let about = Unit_info.of_cmo unit in
  let shapes = List.map (shapes_of to_all) shapes in
  (* the last one that says it counts *)
  let one name = List.iter (fun all -> Option.iter (fun shape -> Shape.Store.set ~name (Shape.of_string shape)) (Hashtbl.find_opt all name)) shapes in
  List.iter one (Names.elements (Names.union about.requires about.provides));
  let code = Parse_bytecode.from_cmo ~includes:[ Filename.dirname from ] ~include_cmis:false ~debug:false unit file in
  Out_channel.with_open_bin into @@ fun out ->
  let out = Pretty_print.to_out_channel out in
  Driver.configure out;
  List.iter (Pretty_print.string out) [ Global_constant.header ^ "\n"; Build_info.to_string (Build_info.create `Cmo); "\n"; Unit_info.to_string about ];
  ignore (Driver.f ~standalone:false ~shapes:true ~link:`No ~wrap_with_fun:`Iife ~source_map:false ~formatter:out code.code)

let () =
  Gc.set { (Gc.get ()) with minor_heap_size = 1024 * 1024; space_overhead = 1000 };
  Config.set_target `JavaScript;
  Config.set_effects_backend `Disabled;
  Linker.reset ();
  let one it = Linker.load_fragments ~target_env:Target_env.Isomorphic ~filename:(Builtins.File.name it) (Linker.Fragment.parse_builtin it) in
  List.iter one Js_of_ocaml_compiler_runtime_files.runtime;
  Linker.check_deps ();
  let news, to_all = Unix.pipe ~cloexec:true () in
  Unix.set_nonblock to_all;
  match Fur_copies.words ~also:(news, fun () -> take news) () with
  | [] -> exit 2
  | _ :: words ->
    (* what is wrong, js_of_ocaml itself says better: nobody hears how this one ended, so that one is asked *)
    (try compile to_all (read_call { shapes = []; into = ""; from = "" } words) with _ -> Unix.kill (Unix.getpid ()) Sys.sigkill);
    exit 0
