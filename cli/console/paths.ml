(* See paths.mli. A short socket name under the temp dir, keyed by the project AND its database. *)

(* the storage a MONGO_URL names, without a burrow:// authority: the dev server advertises a mongosh
   endpoint ([burrow://localhost:27017/abs/path]) where a bare console names the same data
   ([burrow:///abs/path]) — one database, one console *)
let storage url =
  let p = "burrow://" in
  let n = String.length p in
  if String.length url > n && String.sub url 0 n = p then
    match String.index_from_opt url n '/' with Some i -> String.sub url i (String.length url - i) | None -> url
  else url

let temporary name =
  let path = Filename.concat (Filename.get_temp_dir_name ()) name in
  if String.length path <= 100 then path else Filename.concat "/tmp" name

let socket ~root ~db =
  let h = Digest.to_hex (Digest.string (root ^ "\000" ^ storage db)) in
  temporary (Printf.sprintf "fennec-con-%s.sock" (String.sub h 0 16))

let%test "a socket has a path that a socket may have, however deep the temporary folder is" =
  let folder = Filename.get_temp_dir_name () in
  Filename.set_temp_dir_name (String.make 90 'x');
  let deep = socket ~root:"/app" ~db:":memory:" in
  Filename.set_temp_dir_name folder;
  String.length deep <= 100

let%test "one database, one socket — whatever authority the URL carries" =
  socket ~root:"/app" ~db:"burrow://localhost:27017/app/.fennec/db/4000/fennec"
  = socket ~root:"/app" ~db:"burrow:///app/.fennec/db/4000/fennec"

let%test "another database is another console (a test's sandbox never attaches to the dev one)" =
  socket ~root:"/app" ~db:"burrow:///tmp/e2e-db" <> socket ~root:"/app" ~db:"burrow:///app/.fennec/db/4000/fennec"
  && socket ~root:"/app" ~db:":memory:" <> socket ~root:"/other" ~db:":memory:"
