(* See paths.mli. A short socket name under the temp dir, keyed by the project AND its database. *)

let without_endpoint address =
  let burrow = "burrow://" in
  let after = String.length burrow in
  match if String.starts_with ~prefix:burrow address then String.index_from_opt address after '/' else None with
  | Some path -> burrow ^ String.sub address path (String.length address - path)
  | None -> address

let%test "an address without its endpoint is that of the same data" =
  without_endpoint "burrow://localhost:27017/app/db" = "burrow:///app/db" && without_endpoint "burrow:///app/db" = "burrow:///app/db"
  && without_endpoint ":memory:" = ":memory:" && without_endpoint "mongodb://localhost:27017/db" = "mongodb://localhost:27017/db"

let temporary name =
  let path = Filename.concat (Filename.get_temp_dir_name ()) name in
  if String.length path <= 100 then path else Filename.concat "/tmp" name

let socket ~root ~db =
  let h = Digest.to_hex (Digest.string (root ^ "\000" ^ without_endpoint db)) in
  temporary (Printf.sprintf "fennec-con-%s.sock" (String.sub h 0 16))

let log ~socket = Filename.remove_extension socket ^ ".log"

let%test "a socket has a path that a socket may have, however deep the temporary folder is" =
  let folder = Filename.get_temp_dir_name () in
  Filename.set_temp_dir_name (String.make 90 'x');
  let deep = socket ~root:"/app" ~db:":memory:" in
  Filename.set_temp_dir_name folder;
  String.length deep <= 100

let%test "one database, one socket, with an endpoint or without" =
  socket ~root:"/app" ~db:"burrow://localhost:27017/app/.fennec/db/4000/fennec"
  = socket ~root:"/app" ~db:"burrow:///app/.fennec/db/4000/fennec"

let%test "another database is another console (a test's sandbox never attaches to the dev one)" =
  socket ~root:"/app" ~db:"burrow:///tmp/e2e-db" <> socket ~root:"/app" ~db:"burrow:///app/.fennec/db/4000/fennec"
  && socket ~root:"/app" ~db:":memory:" <> socket ~root:"/other" ~db:":memory:"
