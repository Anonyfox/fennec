(* See assets.mli. *)

type change = Nothing | Css_only | Reload

let classify ~css ~other = if other then Reload else if css then Css_only else Nothing

let%test "styles alone are swapped, and anything else needs a reload" =
  classify ~css:false ~other:false = Nothing && classify ~css:true ~other:false = Css_only
  && classify ~css:false ~other:true = Reload && classify ~css:true ~other:true = Reload

type t = { dir : string; hashes : (string, Digest.t) Hashtbl.t }

let create ~dir = { dir; hashes = Hashtbl.create 64 }

(* every served .css/.js/.mjs under [dir], recursively *)
let rec collect dir acc =
  match Sys.readdir dir with
  | exception _ -> acc
  | entries ->
    Array.fold_left
      (fun acc f ->
        let p = Filename.concat dir f in
        if (try Sys.is_directory p with _ -> false) then collect p acc
        else match Filename.extension f with ".css" | ".js" | ".mjs" -> p :: acc | _ -> acc)
      acc entries

let poll t =
  let css = ref false and other = ref false in
  let seen = Hashtbl.create 64 in
  List.iter
    (fun p ->
      Hashtbl.replace seen p ();
      match (try Some (Digest.file p) with _ -> None) with
      | None -> ()
      | Some h -> (
        match Hashtbl.find_opt t.hashes p with
        | Some old when old = h -> ()
        | _ ->
          Hashtbl.replace t.hashes p h;
          if Filename.extension p = ".css" then css := true else other := true))
    (collect t.dir []);
  (* tracked files that vanished this pass were deleted: forget them (so their hash can't linger
     forever) and force a full reload — a removed stylesheet/script changes the page, and a CSS
     hot-swap would just re-request a now-404 file. *)
  let deleted = Hashtbl.fold (fun p _ acc -> if Hashtbl.mem seen p then acc else p :: acc) t.hashes [] in
  if deleted <> [] then other := true;
  List.iter (Hashtbl.remove t.hashes) deleted;
  classify ~css:!css ~other:!other

let seed t = ignore (poll t)

let%test_unit "what has changed in the folder of the bundles, also below it, and what has gone" =
  Hunt_unit.with_files [ ("main.css", "a{}"); ("main.js", "x=1") ] @@ fun dir ->
  let write name text = Out_channel.with_open_bin (Filename.concat dir name) (fun out -> output_string out text) in
  let t = create ~dir in
  seed t;
  let then_ what change expected = change (); Hunt_unit.check what (poll t = expected && poll t = Nothing) in
  then_ "nothing since the start" ignore Nothing;
  then_ "a style" (fun () -> write "main.css" "a{color:red}") Css_only;
  then_ "a script" (fun () -> write "main.js" "x=2") Reload;
  then_ "a style that is gone" (fun () -> Sys.remove (Filename.concat dir "main.css")) Reload;
  Unix.mkdir (Filename.concat dir "sub") 0o755;
  then_ "a new module below" (fun () -> write "sub/app.mjs" "export const x = 1") Reload;
  then_ "and a change of it" (fun () -> write "sub/app.mjs" "export const x = 2") Reload
