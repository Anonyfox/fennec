type state = Making of { pid : int; making : string } | Made | Wrong of string
type t = { own : string; into : string; mutable state : state }

let ( / ) = Filename.concat
let rec make_folder path = if not (Sys.file_exists path) then (make_folder (Filename.dirname path); try Unix.mkdir path 0o755 with Unix.Unix_error (EEXIST, _, _) -> ())
let rec wait flags pid = match Unix.waitpid flags pid with 0, _ -> None | _, status -> Some status | exception Unix.Unix_error (EINTR, _, _) -> wait flags pid
let said_by making = try In_channel.with_open_bin (making / "said") In_channel.input_all with Sys_error _ -> ""

let rec remove path =
  try if (Unix.lstat path).st_kind = S_DIR then (Array.iter (fun name -> remove (path / name)) (Sys.readdir path); Unix.rmdir path) else Unix.unlink path
  with Unix.Unix_error _ | Sys_error _ -> ()

(* Each version of Fennec and of OCaml leaves its own there, of ten megabytes and more. One that nobody has called for a week goes. *)
let a_week = 7. *. 86400.

let used folder own =
  let now = Unix.time () in
  let is_old path = match Unix.stat path with { st_mtime; _ } -> now -. st_mtime > a_week | exception Unix.Unix_error _ -> false in
  (try Unix.utimes own 0. 0. with Unix.Unix_error _ -> ());
  Array.iter (fun name -> if is_old (folder / name) then remove (folder / name)) (try Sys.readdir folder with Sys_error _ -> [||])

let version compiler =
  let from = Unix.open_process_args_in compiler [| compiler; "-version" |] in
  let said = In_channel.input_all from in
  ignore (Unix.close_process_in from);
  said

let begin_ ~compiler ~folder ?(of_ = "") ~into texts options =
  match version compiler with
  | exception Unix.Unix_error (why, _, _) -> { own = folder; into; state = Wrong (compiler ^ ": " ^ Unix.error_message why) }
  | version ->
    let own = folder / Digest.to_hex (Digest.string (String.concat "\000" (of_ :: compiler :: version :: List.map snd texts @ options))) in
    if Sys.file_exists (own / into) then (used folder own; { own; into; state = Made })
    else begin
      (* two that make it at once make the same *)
      let making = Printf.sprintf "%s.%d" own (Unix.getpid ()) in
      make_folder making;
      let write (name, text) =
        Out_channel.with_open_bin (making / name) (fun out -> Out_channel.output_string out text);
        (* OCaml would leave what comes of C where it is called, and the linker takes it as it is *)
        if Filename.check_suffix name ".c" then [ "-ccopt"; Filename.quote (making / name) ] else [ making / name ]
      in
      let words = (compiler :: "-w" :: "-a" :: "-I" :: making :: options) @ List.concat_map write texts @ [ "-o"; making / into ] in
      let out = Unix.openfile (making / "said") [ O_WRONLY; O_CREAT; O_TRUNC; O_CLOEXEC ] 0o644 in
      let pid = Fun.protect ~finally:(fun () -> Unix.close out) (fun () -> Unix.create_process compiler (Array.of_list words) Unix.stdin out out) in
      { own; into; state = Making { pid; making } }
    end

let hear t flags =
  match t.state with
  | Made | Wrong _ -> ()
  | Making { pid; making } -> (
    match wait flags pid with
    | None -> ()
    | Some (WEXITED 0) -> (try Unix.rename making t.own with Unix.Unix_error _ -> ()); t.state <- (if Sys.file_exists (t.own / t.into) then Made else Wrong (t.own ^ " cannot be written"))
    | Some _ -> t.state <- Wrong (said_by making))

let told t = match t.state with Making _ -> `Making | Made -> `Made (t.own / t.into) | Wrong why -> `Wrong why
let state t = hear t [ WNOHANG ]; told t

let make ~compiler ~folder ?of_ ~into texts options =
  let t = begin_ ~compiler ~folder ?of_ ~into texts options in
  hear t [];
  match told t with `Made file -> Ok file | `Wrong why -> Error why | `Making -> Error "it does not end"

let stop t = match t.state with Making { pid; _ } -> (try Unix.kill pid Sys.sigkill with Unix.Unix_error _ -> ()); ignore (wait [] pid); t.state <- Wrong "nobody needs it" | Made | Wrong _ -> ()

let%test_unit "made once, and again when it is another text [budget 2s: compiles some programs]" =
  Hunt_unit.with_files [] @@ fun folder ->
  let compiler = String.trim (let from = Unix.open_process_in "command -v ocamlc.opt || command -v ocamlc" in Fun.protect ~finally:(fun () -> ignore (Unix.close_process_in from)) (fun () -> In_channel.input_all from)) in
  let make text = make ~compiler ~folder ~into:"it.cmo" [ ("it.ml", text) ] [ "-c" ] in
  let one = make "let x = 1" in
  let when_ file = (Unix.stat (Result.get_ok file)).st_mtime in
  let was = when_ one in
  Hunt_unit.check "it is there" (make "let x = 1" = one && when_ one = was);
  Hunt_unit.check "another text is another one" (Result.is_ok (make "let x = 2") && make "let x = 2" <> one);
  let folder_of made = Filename.dirname (Result.get_ok made) in
  let two = make "let x = 2" in
  Unix.utimes (folder_of one) 1. 1.;
  Hunt_unit.check "one that nobody has called for long goes" (make "let x = 2" = two && not (Sys.file_exists (folder_of one)));
  Hunt_unit.check "what is wrong with it" (match make "let x : int = \"\"" with Error why -> Hunt_unit.contains why "type string" | Ok _ -> false);
  Hunt_unit.check "no compiler" (state (begin_ ~compiler:"/no/such/compiler" ~folder ~into:"it.cmo" [] []) <> `Making)
