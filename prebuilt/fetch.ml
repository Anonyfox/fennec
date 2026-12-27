(* See fetch.mli. *)

let home ~getenv =
  match getenv "XDG_CACHE_HOME" with
  | Some folder when not (Filename.is_relative folder) -> Some (Filename.concat folder "fennec")
  | _ -> Option.map (fun home -> List.fold_left Filename.concat home [ ".cache"; "fennec" ]) (match getenv "HOME" with Some "" -> None | home -> home)

let%test "the folder for such things, as the system says it" =
  let home vars = home ~getenv:(fun name -> List.assoc_opt name vars) in
  home [ ("HOME", "/home/me") ] = Some "/home/me/.cache/fennec"
  && home [ ("HOME", "/home/me"); ("XDG_CACHE_HOME", "/big/cache") ] = Some "/big/cache/fennec"
  && home [ ("HOME", "/home/me"); ("XDG_CACHE_HOME", "") ] = Some "/home/me/.cache/fennec"
  && home [] = None

let place ~home ~version ~checksum = List.fold_left Filename.concat home [ version ^ "-" ^ String.sub checksum 0 12; "fennec" ]

let rec make_folder path =
  if not (Sys.file_exists path) then begin
    make_folder (Filename.dirname path);
    try Unix.mkdir path 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
  end

let remove path = try Sys.remove path with Sys_error _ -> ()

(* The exit of a program, with this in its stdin and stdout. 127 where there is none of that name *)
let run ?(from = Unix.stdin) ?(into = Unix.stderr) command =
  match Unix.create_process (List.hd command) (Array.of_list command) from into Unix.stderr with
  | exception Unix.Unix_error _ -> 127
  | pid -> ( match snd (Unix.waitpid [] pid) with Unix.WEXITED status -> status | _ -> 1)

let download address file =
  let rec by = function
    | [] -> Error "neither curl nor wget is here to fetch it with"
    | command :: others -> ( match run command with 0 -> Ok () | 127 -> by others | _ -> Error (Printf.sprintf "%s did not get %s" (List.hd command) address))
  in
  by [ [ "curl"; "-fsSL"; "--retry"; "2"; "-o"; file; address ]; [ "wget"; "-q"; "-O"; file; address ] ]

let unpack packed file =
  let from = Unix.openfile packed [ O_RDONLY; O_CLOEXEC ] 0 and into = Unix.openfile file [ O_WRONLY; O_CREAT; O_TRUNC; O_CLOEXEC ] 0o755 in
  let status = Fun.protect ~finally:(fun () -> Unix.close from; Unix.close into) (fun () -> run ~from ~into [ "gzip"; "-dc" ]) in
  if status = 0 then Ok () else Error "what came is no packed program"

let check checksum file =
  if Digest.BLAKE256.to_hex (Digest.BLAKE256.file file) = checksum then Ok () else Error "what came is not the program of this version"

let ( let* ) = Result.bind

let fetch ~from ~checksum place =
  let packed = place ^ ".gz" and whole = place ^ ".new" in
  Fun.protect ~finally:(fun () -> remove packed; remove whole) @@ fun () ->
  let* () = download from packed in
  let* () = unpack packed whole in
  let* () = check checksum whole in
  Ok (Sys.rename whole place)

let get ~from ~checksum place =
  try
    make_folder (Filename.dirname place);
    let turn = Unix.openfile (place ^ ".lock") [ O_RDWR; O_CREAT; O_CLOEXEC ] 0o644 in
    Fun.protect ~finally:(fun () -> Unix.close turn) @@ fun () ->
    Unix.lockf turn F_LOCK 0;
    if Sys.file_exists place then Ok () else fetch ~from ~checksum place
  with
  | Unix.Unix_error (error, _, path) -> Error (path ^ ": " ^ Unix.error_message error)
  | Sys_error why -> Error why

let%fixture with_packed content test =
  Hunt_unit.with_files [ ("fennec", content) ] (fun folder ->
      let file = Filename.concat folder "fennec" in
      let into = Unix.openfile (file ^ ".gz") [ O_WRONLY; O_CREAT; O_CLOEXEC ] 0o644 in
      let status = Fun.protect ~finally:(fun () -> Unix.close into) (fun () -> run ~into [ "gzip"; "-c"; file ]) in
      Hunt_unit.check "packed" (status = 0);
      test ~from:("file://" ^ file ^ ".gz") ~checksum:Digest.BLAKE256.(to_hex (string content)) (Filename.concat folder "cache/1-abc/fennec"))

let%test_unit "it comes once, whole, and can be started [budget 2s: starts programs]" =
  with_packed "#!/bin/sh\nexit 7\n" (fun ~from ~checksum place ->
      Hunt_unit.check "it comes" (get ~from ~checksum place = Ok ());
      Hunt_unit.check "it starts" (run [ place ] = 7);
      Hunt_unit.check "nothing else is left" (List.sort compare (Array.to_list (Sys.readdir (Filename.dirname place))) = [ "fennec"; "fennec.lock" ]);
      Hunt_unit.check "nobody asks again" (get ~from:"file:///nowhere" ~checksum place = Ok ()))

let%test_unit "another one is never put there [budget 2s: starts programs]" =
  with_packed "#!/bin/sh\nexit 7\n" (fun ~from ~checksum:_ place ->
      Hunt_unit.check "it is refused" (get ~from ~checksum:(String.make 64 '0') place = Error "what came is not the program of this version");
      Hunt_unit.check "and is gone" (Sys.readdir (Filename.dirname place) = [| "fennec.lock" |]))
