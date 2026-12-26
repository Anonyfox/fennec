(* What the index reads of hunt, as one text that is kept here: whoever installs Fennec does not get hunt for the sake of its
   documentation. dune compares the text with the hunt that is installed when the tests run, and [dune promote] renews it. *)

let head = "==== "

(* the files of hunt's folder that say something to the index: what a test writes, what that includes, and the syntax *)
let files ~dir =
  let read file = Option.value (Files.read_file (Filename.concat dir file)) ~default:"" in
  let includes_or_is_shown =
    let shown = List.map (fun (_, target) -> String.uncapitalize_ascii target ^ ".mli") (Doc_extract.module_aliases (read "hunt.mli")) in
    fun file ->
      Filename.check_suffix file ".mli"
      && (file = "hunt.mli" || List.mem file shown || Doc_extract.functor_results ~file ~contents:(read file) <> [])
  in
  let documents_syntax file =
    Filename.check_suffix file ".ml"
    && match Ppx_syntax.extract ~package:"hunt" ~library:"hunt.ppx" ~file ~contents:(read file) with [], _, [] -> false | _ -> true
  in
  let of_ folder holds =
    List.filter holds (List.map (fun f -> if folder = "" then f else folder ^ "/" ^ f) (Array.to_list (Files.entries_of (Filename.concat dir folder))))
  in
  of_ "" includes_or_is_shown @ [ "unit/hunt_unit.mli"; "prop/hunt_prop.mli" ] @ of_ "ppx/rules" documents_syntax

let write ~dir out =
  List.iter
    (fun file -> Printf.fprintf out "%s%s\n%s" head file (Option.get (Files.read_file (Filename.concat dir file))))
    (files ~dir)

(* [f] with a folder that has these files *)
let unfolded text f =
  let dir = Filename.temp_dir "hunt" "" in
  let rec remove path =
    if Sys.is_directory path then (Array.iter (fun name -> remove (Filename.concat path name)) (Sys.readdir path); Sys.rmdir path) else Sys.remove path
  in
  let rec make path = if not (Sys.file_exists path) then (make (Filename.dirname path); Sys.mkdir path 0o755) in
  Fun.protect ~finally:(fun () -> remove dir) @@ fun () ->
  let rec each_file = function
    | first :: rest when String.starts_with ~prefix:head first ->
      let rec lines_until_next = function line :: rest when not (String.starts_with ~prefix:head line) -> let l, r = lines_until_next rest in (line :: l, r) | rest -> ([], rest) in
      let lines, rest = lines_until_next rest in
      let path = Filename.concat dir (String.sub first (String.length head) (String.length first - String.length head)) in
      make (Filename.dirname path);
      Out_channel.with_open_bin path (fun out -> List.iter (fun line -> output_string out (line ^ "\n")) lines);
      each_file rest
    | _ -> ()
  in
  each_file (String.split_on_char '\n' (String.trim text));
  f dir

let%test "each file is there again" =
  unfolded "==== a.mli\nval a : int\n\nval b : int\n==== ppx/rules/b.ml\nlet b = 1\n" (fun dir ->
      Files.read_file (Filename.concat dir "a.mli") = Some "val a : int\n\nval b : int\n" && Files.read_file (Filename.concat dir "ppx/rules/b.ml") = Some "let b = 1\n")
