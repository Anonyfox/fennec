(* See standing.mli. *)

type program = { copies : Fur_copies.t; was : float * int }
type t = { programs : (string, program) Hashtbl.t; mutable that_names : string option (* the one that is asked instead of ocamldep *) }

let create () = { programs = Hashtbl.create 4; that_names = None }
let stamp file = match Unix.stat file with { st_mtime; st_ino; _ } -> (st_mtime, st_ino) | exception Unix.Unix_error _ -> (0., 0)

(* as many words as a call of dune's may have *)
let room = 48

let kind path = match Filename.remove_extension (Filename.basename path) with "fur" -> `Fur | "ppx" -> `Ppx | "ocamldep" -> `Ocamldep | _ -> `Other

let standing t path =
  (* both sides of an app come to it by ways of their own *)
  let path = try Unix.realpath path with Unix.Unix_error _ -> path in
  let now = stamp path in
  match Hashtbl.find_opt t.programs path with
  | Some { copies; was } when was = now -> copies
  | before ->
    Option.iter (fun { copies; _ } -> Fur_copies.close copies) before;
    let words = if kind path = `Ppx then "-copies" :: List.init room (Fun.const "-nothing") else [ "copies" ] in
    let copies = Fur_copies.start (path :: words) in
    Hashtbl.replace t.programs path { copies; was = now };
    copies

let begin_ t path =
  match kind path with
  | `Fur -> ignore (standing t path)
  | `Ppx -> ignore (standing t path); if t.that_names = None then t.that_names <- Some path
  | `Ocamldep | `Other -> ()

let call t ~folder ~settings ?output words =
  match words with
  | [] -> None
  | program :: rest ->
    let whole = if Filename.is_relative program then Filename.concat folder program else program in
    let output = Option.map (fun file -> if Filename.is_relative file then Filename.concat folder file else file) output in
    let ask path words = Fur_copies.call (standing t path) ~folder ~settings ?output words in
    match (kind program, t.that_names) with
    | `Fur, _ -> ask whole rest
    | `Ppx, _ -> ask whole (Filename.basename program :: rest)
    | `Ocamldep, Some ppx -> ask ppx ("ocamldep" :: rest)
    | (`Ocamldep | `Other), _ -> None

let close t =
  Hashtbl.iter (fun _ { copies; _ } -> Fur_copies.close copies) t.programs;
  Hashtbl.reset t.programs
