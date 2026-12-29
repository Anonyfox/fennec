(* Modules are linked into this program while it runs, and are not run. That is for its copies to do: linking is nearly all that loading a module costs
   (0.15 ms, and 0.002 for running a small one), so each is linked once for all copies to come.

   Dynlink runs what it links and takes a name only once. Here a module keeps its place in the table of all modules, and what comes later under its name
   takes that. So those that use it, and are the same as before, find the new one. *)

open Cmo_format

type edges = {
  name : int;
  needs : int list;  (** the modules that have to have been run before it *)
  interfaces : (int * int) array;  (** what it was compiled against: a module, and which interface of it *)
}

type piece = {
  edges : edges;
  code : Meta.bytecode;
  run : Meta.closure;
  constants : int list;  (** where its texts and other constants are in the table of all modules *)
}

exception Does_not_fit of string

let numbers : (string, int) Hashtbl.t = Hashtbl.create 4096
let names = ref (Array.make 4096 "")

(* from 1, for an array of numbers begins with none *)
let number name =
  match Hashtbl.find_opt numbers name with
  | Some number -> number
  | None ->
    let number = Hashtbl.length numbers + 1 in
    Hashtbl.replace numbers name number;
    if number >= Array.length !names then names := Array.append !names (Array.make number "");
    !names.(number) <- name;
    number

(* The compiler's own modules are in this program too, and nobody else's code may take them for something of its own. *)
let is_everybodys name =
  List.exists (fun prefix -> String.starts_with ~prefix name) [ "Stdlib__"; "Camlinternal" ] || List.mem name [ "Stdlib"; "Unix"; "UnixLabels"; "Thread"; "Event" ]

(* what each copy has already: which modules, and which interface of each is meant *)
let there = ref (Bytes.make 4096 '\000')
let meant = ref (Array.make 4096 0)

let have name =
  if name >= Bytes.length !there then there := Bytes.cat !there (Bytes.make name '\000');
  Bytes.set !there name '\001'

let mean (name, interface) =
  if name >= Array.length !meant then meant := Array.append !meant (Array.make name 0);
  !meant.(name) <- interface

let interfaces imports = List.filter_map (fun (name, digest) -> Option.map (fun digest -> (number name, number digest)) digest) imports

let () =
  let own = List.filter (fun (name, _) -> is_everybodys name) (Symtable.init_toplevel ()) in
  List.iter (fun (name, _) -> if Symtable.is_global_defined (Glob_compunit (Compunit name)) then have (number name)) own;
  List.iter mean (interfaces own)

let placed : (string, unit) Hashtbl.t = Hashtbl.create 1024

(* The first time it is told that a name is defined here, the linker gives it a place. After that it is only asked for it. *)
let place (Compunit name as unit) =
  if not (Hashtbl.mem placed name) then begin
    Symtable.patch_object (Bigarray.Array1.create Bigarray.char Bigarray.c_layout 4) [ (Reloc_setcompunit unit, 0) ];
    Hashtbl.replace placed name ()
  end

let is_constant = function Reloc_literal _, _ -> true | _ -> false

(* as the linker has written it *)
let number_at code at = List.fold_left (fun number i -> (number lsl 8) lor Char.code (Bigarray.Array1.get code (at + i))) 0 [ 3; 2; 1; 0 ]

let link_unit file (unit : compilation_unit) =
  let (Compunit name) = unit.cu_name in
  seek_in file unit.cu_pos;
  let code = Bigarray.Array1.create Bigarray.char Bigarray.c_layout unit.cu_codesize in
  if In_channel.really_input_bigarray file code 0 unit.cu_codesize = None then raise End_of_file;
  place unit.cu_name;
  Symtable.patch_object code (List.map (function Reloc_setcompunit unit, at -> (Reloc_getcompunit unit, at) | other -> other) unit.cu_reloc);
  Symtable.update_global_table ();
  let constants = List.filter_map (fun ((_, at) as place) -> if is_constant place then Some (number_at code at) else None) unit.cu_reloc in
  let events = if unit.cu_debug = 0 then [||] else (seek_in file unit.cu_debug; [| (Compression.input_value file : Instruct.debug_event list) |]) in
  let code, run = Meta.reify_bytecode code events None in
  let needs = List.sort_uniq compare (unit.cu_required_compunits @ Symtable.required_compunits unit.cu_reloc) in
  let needs = List.filter_map (fun (Compunit other) -> if other = name then None else Some (number other)) needs in
  { edges = { name = number name; needs; interfaces = Array.of_list (interfaces unit.cu_imports) }; code; run; constants }

let said = function
  | Symtable.Error why -> Format.asprintf "%a" Symtable.report_error why
  | Failure why | Sys_error why -> why
  | End_of_file -> "it is no compiled file"
  | why -> Printexc.to_string why

(* the modules of a .cmo or .cma *)
let link path =
  try
    In_channel.with_open_bin path @@ fun file ->
    let magic = really_input_string file (String.length Config.cmo_magic_number) in
    seek_in file (input_binary_int file);
    if magic = Config.cmo_magic_number then [ link_unit file (input_value file : compilation_unit) ]
    else if magic = Config.cma_magic_number then begin
      let library : library = input_value file in
      (* one after the other: what is there already may be named again *)
      List.iter (fun name -> Dll.open_dlls Dll.For_execution [ Dll.extract_dll_name name ]) library.lib_dllibs;
      List.map (link_unit file) library.lib_units
    end
    else raise End_of_file
  with why -> raise (Does_not_fit (Printf.sprintf "%s: %s" path (said why)))

(* ---- for all copies to come ---- *)

(* a file, and what is linked of it as it is now *)
type file = { path : string; mutable linked : piece list option }

let files : (string, file) Hashtbl.t = Hashtbl.create 1024

let file path =
  match Hashtbl.find_opt files path with
  | Some file -> file
  | None -> let file = { path; linked = None } in Hashtbl.replace files path file; file

let pieces file = match file.linked with Some pieces -> pieces | None -> let pieces = link file.path in file.linked <- Some pieces; pieces

(* The linker gives each constant a place of its own, for good. What an app says in all its languages is some megabytes of them, which would be here once more after each save. *)
let release piece =
  Meta.release_bytecode piece.code;
  let all = Meta.global_data () in
  List.iter (fun at -> all.(at) <- Obj.repr 0) piece.constants

let forget path =
  let file = file path in
  Option.iter (List.iter release) file.linked;
  file.linked <- None

(* What was found to fit: a server and some tests, as they are and as they were. Hardly any save changes one of the edges, and to look at all of those of a large app
   takes ten milliseconds. *)
let fitting = ref []

(* run here, so every copy has it *)
let load path =
  fitting := [];
  let run piece = ignore (piece.run ()); have piece.edges.name; Array.iter mean piece.edges.interfaces in
  let pieces = link path in
  try List.iter run pieces with why -> raise (Does_not_fit (Printf.sprintf "%s: %s" path (Printexc.to_string why)))

(* A module that was compiled against another one than is there would read what is somewhere else in memory. *)
let look_at all_edges =
  let all = Hashtbl.length numbers + 1 in
  let there = Bytes.cat !there (Bytes.make (max 0 (all - Bytes.length !there)) '\000') and meant = Array.append !meant (Array.make (max 0 (all - Array.length !meant)) 0) in
  let wrong name why = raise (Does_not_fit (!names.(name) ^ " " ^ why)) in
  let look one =
    Array.iter (fun (name, interface) -> if meant.(name) = 0 then meant.(name) <- interface else if meant.(name) <> interface then wrong one.name ("was compiled against another " ^ !names.(name))) one.interfaces;
    List.iter (fun name -> if Bytes.get there name = '\000' then wrong one.name ("needs " ^ !names.(name) ^ ", which is not there")) one.needs;
    if Bytes.get there one.name <> '\000' then wrong one.name "is there already";
    Bytes.set there one.name '\001'
  in
  List.iter look all_edges

let check pieces =
  let edges = List.map (fun piece -> piece.edges) pieces in
  let same a b = a == b || (a.name = b.name && a.needs = b.needs && a.interfaces = b.interfaces) in
  let are_same others = List.compare_lengths others edges = 0 && List.for_all2 same others edges in
  let others = List.filter (fun others -> not (are_same others)) !fitting in
  if List.compare_lengths others !fitting = 0 then look_at edges;
  fitting := edges :: List.filteri (fun i _ -> i < 3) others

(* ---- in a copy ---- *)

let run pieces = List.iter (fun piece -> ignore (piece.run ())) pieces
