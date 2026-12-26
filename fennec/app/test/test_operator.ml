(* What somebody can ask of a finished server on its command line, and that an older program leaves newer data alone. The server is this
   program, started again: of the first version, or of the second, which has one migration more. *)

module Migration = Fennec_pulse_workflow.Migration

let products = lazy (Fennec_data.collection ~name:"products" ())
let price () = match Fennec_data.find (Lazy.force products) (Burrow_core.Backend.query ()) with [ row ] -> Bson.get row "price" | _ -> None
let set_price n _ = Migration.[ set [ ("price", Bson.int n) ] ]

let () =
  match Sys.getenv_opt "VERSION" with
  | None -> ()
  | Some version ->
    let register = Migration.register ~written:"" ~compatible:false in
    register ~date:"2026-01-01" ~file:"migrations/first_products.ml" ~how:At_start (fun () ->
        ignore (Fennec_data.insert_many (Lazy.force products) [ Bson.(doc [ ("_id", str "stove"); ("price", int 1) ]) ]));
    if version = "2" then register ~date:"2026-02-01" ~file:"migrations/dearer.ml" ~how:At_start (fun () -> Migration.each "products" (set_price 2));
    register ~date:"2026-01-02" ~file:"migrations/repair.ml" ~how:By_hand (fun () -> Migration.each "products" (set_price 3));
    (* what the database has, told by each start *)
    Migration.ensure ~file:"migrations/told.ml" "the price is told" (fun () ->
        Printf.printf "price %s\n%!" (match price () with Some (Int n) -> string_of_int n | _ -> "?"));
    Fennec.serve [];
    exit 0

let failed = ref false

let check name ((status, said) as ended) expected =
  let ok = expected ended in
  Printf.printf "  %s %s\n%!" (if ok then "ok  " else "FAIL") name;
  if not ok then begin
    failed := true;
    Printf.printf "    %s\n    %s\n%!" (match status with Unix.WEXITED n -> Printf.sprintf "exit %d" n | _ -> "killed") said
  end

let contains part text = match Str.search_forward (Str.regexp_string part) text 0 with _ -> true | exception Not_found -> false

let () =
  let dir = Unix.realpath (Filename.temp_dir "fennec-operator" "") in
  let files = Filename.concat dir "main" in
  let server version arguments =
    let ours = [ ("VERSION", version); ("MONGO_URL", "burrow://" ^ files); ("FENNEC_ENV", "production"); ("FENNEC_SECRET", String.make 40 's') ] in
    let is_ours set = List.exists (fun (name, _) -> String.starts_with ~prefix:(name ^ "=") set) ours in
    let others = List.filter (fun set -> not (is_ours set)) (Array.to_list (Unix.environment ())) in
    let env = Array.of_list (List.map (fun (name, value) -> name ^ "=" ^ value) ours @ others) in
    let out = Filename.concat dir "said" in
    let file = Unix.openfile out [ O_WRONLY; O_CREAT; O_TRUNC ] 0o600 in
    let pid = Unix.create_process_env Sys.executable_name (Array.of_list (Sys.executable_name :: arguments)) env Unix.stdin file file in
    Unix.close file;
    let _, status = Unix.waitpid [] pid in
    let said = In_channel.with_open_bin out In_channel.input_all in
    Sys.remove out;
    (status, said)
  in
  let ends status parts (ended, said) = ended = Unix.WEXITED status && List.for_all (fun part -> contains part said) parts in
  check "migrate brings the database up to date, and ends" (server "1" [ "migrate" ]) (ends 0 [ "first_products"; "price 1"; "up to date" ]);
  check "a second time there is nothing to do" (server "1" [ "migrate" ]) (fun ended -> ends 0 [ "price 1" ] ended && not (contains "first_products" (snd ended)));
  check "a newer program does what is new" (server "2" [ "migrate" ]) (ends 0 [ "dearer"; "price 2" ]);
  check "an older program does not touch newer data" (server "1" [ "migrate" ]) (fun ended ->
      ends 1 [ "2026-02-01 dearer"; "--accept-newer" ] ended && not (contains "price" (snd ended)));
  check "unless it is told to" (server "1" [ "migrate"; "--accept-newer" ]) (ends 0 [ "2026-02-01 dearer"; "price 2" ]);
  check "a repair can be tried" (server "2" [ "run"; "repair"; "--dry" ]) (ends 0 [ "repair"; "changed 1 in products"; "only to try it" ]);
  check "and then nothing has changed" (server "2" [ "migrate" ]) (ends 0 [ "price 2" ]);
  check "a repair runs when somebody says so" (server "2" [ "run"; "repair" ]) (ends 0 [ "repair" ]);
  check "and has changed what it should" (server "2" [ "migrate" ]) (ends 0 [ "price 3" ]);
  check "it can be asked whether it is a server at all, and that touches no data" (server "2" [ "check" ]) (fun ended -> ends 0 [ "price 2"; "It starts, and ends." ] ended);
  check "as the database shows" (server "2" [ "migrate" ]) (ends 0 [ "price 3" ]);
  check "a name that is wrong is told, with those that there are" (server "2" [ "run"; "repare" ]) (ends 1 [ "no migration repare"; "repair" ]);
  check "a word that it does not know does not start it" (server "2" [ "--prot"; "80" ]) (ends 2 [ "--prot 80"; "migrate" ]);
  Array.iter (fun name -> Sys.remove (Filename.concat files name)) (Sys.readdir files);
  Sys.rmdir files;
  Sys.rmdir dir;
  if !failed then exit 1
