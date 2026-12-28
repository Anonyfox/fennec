(* The compiler of the project, started once. It is that compiler: its own modules with its own main program, so what comes out is the same to the byte. But of the thirty milliseconds that
   it takes for a small file one is spent on its types. The others go into starting, into the names of a thousand interfaces that it could need and into reading the dozen that it does, and into its collector. Here
   the interfaces are in memory, for all copies, and a copy ends before there is anything to collect.

   It knows neither Fennec nor any app. [fennec] carries this text and has it compiled where the app is. What does not work with it is done by the compiler itself. *)

module Interface = Persistent_env.Persistent_signature

(* A file by what it is and not by its name: each module looks at the others from a folder of its own. *)
type stamp = float * int * int

let stamp file = let it = Unix.stat file in (it.st_mtime, it.st_ino, it.st_size)

(* Packages do not change while this runs, and all of them that were read once stay. Of the app some are read again and again, and there can be thousands. *)
let of_packages : (string, Cmi_format.cmi_infos) Hashtbl.t = Hashtbl.create 512
let of_app : (stamp, Cmi_format.cmi_infos) Hashtbl.t = Hashtbl.create 512
let asked_for : (stamp, unit) Hashtbl.t = Hashtbl.create 512
let size = ref 0
let most_of_app = 16 * 1024 * 1024

(* ---- in a copy ---- *)

(* What the ones after it need not read again. So much at once stays in one piece. *)
let tell to_all letter path =
  let line = Printf.sprintf "%c%s\n" letter path in
  if String.length line <= 512 then try ignore (Unix.write_substring to_all line 0 (String.length line)) with Unix.Unix_error _ -> ()

(* The compiler lists each folder that it may look into before it does anything. For one of an app with thousands of modules, which others change meanwhile, that takes longer than all the rest. So
   those that are named here are not given to it: of a module that somebody means there, the file is looked for. They come before all others.

   One thing needs the list: [Result] is that of the standard library, which is open everywhere, unless a folder has one. So one that has a module with such a name is listed. *)
let of_the_standard_library =
  let one file = if String.starts_with ~prefix:"stdlib__" file && Filename.extension file = ".cmi" then Some (String.uncapitalize_ascii (String.sub file 8 (String.length file - 8))) else None in
  List.filter_map one (Array.to_list (try Sys.readdir Config.standard_library with Sys_error _ -> [||]))

let without_unlisted words =
  let not_listed = match Sys.getenv_opt "FENNEC_NOT_LISTED" with Some folders -> String.split_on_char '\n' folders | None -> [] in
  let is_unlisted folder = List.mem folder not_listed && not (List.exists (fun file -> Sys.file_exists (Filename.concat folder file)) of_the_standard_library) in
  let rec go = function
    | "-I" :: folder :: rest when is_unlisted folder -> let folders, rest = go rest in (folder :: folders, rest)
    | word :: rest -> let folders, rest = go rest in (folders, word :: rest)
    | [] -> ([], [])
  in
  go words

(* The names in the folders stay the compiler's own affair: they decide which module is meant when two have the name, and how a type is called in an error. Whole paths are of packages; the app
   is where the compiler is called. *)
let load to_all unlisted ~allow_hidden ~unit_name =
  let in_unlisted folder = Filename.concat folder (String.uncapitalize_ascii unit_name ^ ".cmi") in
  let found =
    match List.find_opt Sys.file_exists (List.map in_unlisted unlisted) with
    | Some path -> (path, Load_path.Visible)
    | None -> Load_path.find_normalized_with_visibility (unit_name ^ ".cmi")
  in
  match found with
  | exception Not_found -> None
  | _, Load_path.Hidden when not allow_hidden -> None
  | filename, visibility ->
    let cmi =
      if Filename.is_relative filename then
        match Hashtbl.find_opt of_app (stamp filename) with Some cmi -> cmi | None -> tell to_all 'm' (Filename.concat (Sys.getcwd ()) filename); Cmi_format.read_cmi filename
      else
        let file = match Unix.readlink filename with goes_to when not (Filename.is_relative goes_to) -> goes_to | _ | (exception Unix.Unix_error _) -> filename in
        match Hashtbl.find_opt of_packages file with Some cmi -> cmi | None -> tell to_all 'p' file; Cmi_format.read_cmi file
    in
    Some { Interface.filename; cmi; visibility }

(* ---- for all that come after it ---- *)

let take_module file =
  let (_, _, its_size) as now = stamp file in
  if not (Hashtbl.mem asked_for now) then Hashtbl.replace asked_for now ()
  else if not (Hashtbl.mem of_app now) then begin
    size := !size + its_size;
    if !size > most_of_app then (Hashtbl.reset of_app; Hashtbl.reset asked_for; size := its_size);
    let cmi = Cmi_format.read_cmi file in
    (* it can have become another one meanwhile *)
    if stamp file = now then Hashtbl.replace of_app now cmi
  end

let take news =
  let piece = Bytes.create 65536 in
  let one line =
    let path = String.sub line 1 (String.length line - 1) in
    match line.[0] with
    | 'p' -> if not (Hashtbl.mem of_packages path) then Hashtbl.replace of_packages path (Cmi_format.read_cmi path)
    | _ -> take_module path
  in
  let heard = String.split_on_char '\n' (Bytes.sub_string piece 0 (Unix.read news piece 0 65536)) in
  (* what cannot be read is said by who needs it *)
  List.iter (fun line -> try one line with _ -> ()) heard;
  Gc.minor ()

(* ---- what those who use a module have to know of it ---- *)

(* All that has a number of its own in a signature, with that number; and the names of constructors and fields, which have one that nobody else in it says. *)
let each_numbered ?(named = fun _ _ -> ()) (sign : Types.signature) f =
  let open Types in
  let f it (uid : Uid.t) = f (Obj.repr it) uid in
  let labels = List.iter (fun label -> f label label.ld_uid; named (Obj.repr label) label.ld_id) in
  let parts (it : type_declaration) =
    match it.type_kind with
    | Type_record (its, _) -> labels its
    | Type_variant (ways, _) -> List.iter (fun way -> f way way.cd_uid; named (Obj.repr way) way.cd_id; match way.cd_args with Cstr_record its -> labels its | Cstr_tuple _ -> ()) ways
    | Type_abstract _ | Type_open -> ()
  in
  Types.with_type_mark @@ fun mark ->
  let every = Btype.type_iterators mark in
  let all =
    { every with
      it_value_description = (fun all it -> f it it.val_uid; every.it_value_description all it);
      it_type_declaration = (fun all it -> f it it.type_uid; parts it; every.it_type_declaration all it);
      it_extension_constructor = (fun all it -> f it it.ext_uid; every.it_extension_constructor all it);
      it_module_declaration = (fun all it -> f it it.md_uid; every.it_module_declaration all it);
      it_modtype_declaration = (fun all it -> f it it.mtd_uid; every.it_modtype_declaration all it);
      it_class_declaration = (fun all it -> f it it.cty_uid; every.it_class_declaration all it);
      it_class_type_declaration = (fun all it -> f it it.clty_uid; every.it_class_type_declaration all it) }
  in
  all.it_signature all sign

(* The digest of an interface, and the same one again for one that means the same: without the numbers that OCaml gives to all names and definitions it meets, and without where in the source
   something stands and what is said about it there. *)
let face (sign : Types.signature) =
  Clflags.keep_locs := false;
  Clflags.keep_docs := false;
  Ident.reinit ();
  Subst.reset_for_saving ();
  let text it = Marshal.to_string (it : Types.signature) [] in
  (* a copy that is nobody's *)
  let own : Types.signature = Marshal.from_string (text (Subst.signature Make_local (Subst.for_saving Subst.identity) sign)) 0 in
  let instead it was is = for i = 0 to Obj.size it - 1 do if Obj.field it i == was then Obj.set_field it i is done in
  let named it id = instead it (Obj.repr id) (Obj.repr (Ident.create_persistent (Ident.name id))) in
  each_numbered ~named own (fun it uid -> instead it (Obj.repr uid) (Obj.repr Types.Uid.internal_not_actually_unique));
  Digest.to_hex (Digest.string (text own))

(* The other modules that it speaks of: who uses it can come to read those. *)
let shows (sign : Types.signature) =
  let found = Hashtbl.create 16 in
  let is_module (id : Ident.t) = Ident.global id && not (Ident.is_predef id) in
  let rec path : Path.t -> unit = function
    | Pident id -> if is_module id then Hashtbl.replace found (Ident.name id) ()
    | Pdot (within, _) as whole -> if is_module (Path.head within) then Hashtbl.replace found (Path.name whole) ()
    | Papply (a, b) -> path a; path b
    | Pextra_ty (it, _) -> path it
  in
  Types.with_type_mark (fun mark -> let all = { (Btype.type_iterators mark) with it_path = path } in all.it_signature all sign);
  List.sort compare (Hashtbl.fold (fun name () all -> name :: all) found [])

(* With [include] a module takes over definitions of another one, and their numbers and places with them. *)
let takes name (sign : Types.signature) =
  let found = Hashtbl.create 4 in
  each_numbered sign (fun _ uid -> match uid with Item { comp_unit; _ } when comp_unit <> name -> Hashtbl.replace found comp_unit () | _ -> ());
  Hashtbl.fold (fun name () all -> name :: all) found []

(* What a debugger is told of a module has all that is open in it, whatever that is *)
let is_for_debugging code =
  Sys.file_exists code
  && In_channel.with_open_bin code (fun from ->
         ignore (really_input_string from (String.length Config.cmo_magic_number));
         seek_in from (input_binary_int from);
         (input_value from : Cmo_format.compilation_unit).cu_debug <> 0)

let about interface =
  let { Cmi_format.cmi_name; cmi_sign; _ } = Cmi_format.read_cmi interface in
  let takes = takes cmi_name cmi_sign @ if is_for_debugging (Filename.remove_extension interface ^ ".cmo") then [ "*" ] else [] in
  String.concat " " (face cmi_sign :: takes) ^ "\n" ^ String.concat " " (shows cmi_sign) ^ "\n"

(* beside what was made, which is named by -o *)
let rec write_about = function
  | "-o" :: made :: _ ->
    let made = Filename.remove_extension made in
    if Sys.file_exists (made ^ ".cmi") then Out_channel.with_open_bin (made ^ ".about") (fun out -> output_string out (about (made ^ ".cmi")))
  | _ :: rest -> write_about rest
  | [] -> ()

external stay_here : unit -> unit = "fennec_stay_here" [@@noalloc]

let () =
  Gc.set { (Gc.get ()) with minor_heap_size = 4 * 1024 * 1024; space_overhead = 1000 };
  let news, to_all = Unix.pipe ~cloexec:true () in
  Unix.set_nonblock to_all;
  match Fur_copies.words ~also:(news, fun () -> take news) () with
  | [] -> exit 2
  | _ :: "-about" :: interfaces -> List.iter (fun interface -> prerr_string (try about interface with _ -> "\n\n")) interfaces
  | words ->
    stay_here ();
    let unlisted, words = without_unlisted words in
    Interface.load := load to_all unlisted;
    let code = Maindriver.main (Array.of_list words) Format.err_formatter in
    if code = 0 then (try write_about words with _ -> ());
    exit code
