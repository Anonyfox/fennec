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

(* The names in the folders stay the compiler's own affair: they decide which module is meant when two have the name, and how a type is called in an error. Whole paths are of packages; the app
   is where the compiler is called. *)
let load to_all ~allow_hidden ~unit_name =
  match Load_path.find_normalized_with_visibility (unit_name ^ ".cmi") with
  | exception Not_found -> None
  | _, Load_path.Hidden when not allow_hidden -> None
  | filename, visibility ->
    let cmi =
      if Filename.is_relative filename then
        match Hashtbl.find_opt of_app (stamp filename) with Some cmi -> cmi | None -> tell to_all 'm' (Filename.concat (Sys.getcwd ()) filename); Cmi_format.read_cmi filename
      else
        let file = try Unix.readlink filename with Unix.Unix_error _ -> filename in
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

let () =
  Gc.set { (Gc.get ()) with minor_heap_size = 4 * 1024 * 1024; space_overhead = 1000 };
  let news, to_all = Unix.pipe ~cloexec:true () in
  Unix.set_nonblock to_all;
  match Fur_copies.words ~also:(news, fun () -> take news) () with
  | [] -> exit 2
  | words ->
    Interface.load := load to_all;
    exit (Maindriver.main (Array.of_list words) Format.err_formatter)
