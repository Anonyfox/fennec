(* Where the account with an authority and its certificates are kept. Which place is right depends on where the app runs, so it is a
   record of functions that an app can make for itself. *)

type t = {
  get : string -> string option;
  put : string -> string -> unit;
  delete : string -> unit;
  with_lease : string -> (unit -> unit) -> bool;
}

(* one at a time for each key, within this process *)
let one_at_a_time () =
  let held = Hashtbl.create 8 and lock = Mutex.create () in
  fun key f ->
    let mine = Mutex.protect lock (fun () -> (not (Hashtbl.mem held key)) && (Hashtbl.add held key (); true)) in
    mine && Fun.protect ~finally:(fun () -> Mutex.protect lock (fun () -> Hashtbl.remove held key)) f

let memory () =
  let kept = Hashtbl.create 16 and lock = Mutex.create () and alone = one_at_a_time () in
  {
    get = (fun key -> Mutex.protect lock (fun () -> Hashtbl.find_opt kept key));
    put = (fun key text -> Mutex.protect lock (fun () -> Hashtbl.replace kept key text));
    delete = (fun key -> Mutex.protect lock (fun () -> Hashtbl.remove kept key));
    with_lease = (fun key f -> alone key (fun () -> f (); true));
  }

let rec make_folder path =
  if not (Sys.file_exists path) then begin
    make_folder (Filename.dirname path);
    try Unix.mkdir path 0o700 with Unix.Unix_error (EEXIST, _, _) -> ()
  end

(* The system's locks on files hold only other processes off. *)
let alone_here = one_at_a_time ()

let file ~dir =
  let path key = Filename.concat dir (String.map (function ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '.' | '-') as c -> c | _ -> '_') key) in
  let get key =
    match In_channel.with_open_bin (path key) In_channel.input_all with
    | text -> Some text
    | exception Sys_error _ when not (Sys.file_exists (path key)) -> None
  in
  (* for nobody else to read from the first moment on, and there as a whole or not at all, also when the power fails *)
  let put key text =
    make_folder dir;
    let made, out = Filename.open_temp_file ~mode:[ Open_binary ] ~perms:0o600 ~temp_dir:dir "new-" ".tmp" in
    try
      output_string out text;
      flush out;
      Unix.fsync (Unix.descr_of_out_channel out);
      close_out out;
      Sys.rename made (path key)
    with e -> close_out_noerr out; (try Sys.remove made with Sys_error _ -> ()); raise e
  in
  let delete key = try Sys.remove (path key) with Sys_error _ when not (Sys.file_exists (path key)) -> () in
  (* A lock and not the mere existence of the file, which stays: the system takes the lock away when its process ends, in whatever way. *)
  let with_lease key f =
    let path = path (key ^ ".lock") in
    alone_here path @@ fun () ->
    make_folder dir;
    let file = Unix.openfile path [ O_RDWR; O_CREAT; O_CLOEXEC ] 0o600 in
    Fun.protect ~finally:(fun () -> Unix.close file) @@ fun () ->
    match Unix.lockf file F_TLOCK 0 with
    | () -> f (); true
    | exception Unix.Unix_error ((EAGAIN | EACCES), _, _) -> false
    | exception Unix.Unix_error (code, _, _) -> raise (Sys_error (Printf.sprintf "%s cannot be locked (%s), so nobody could tell whether another process orders, too" path (Unix.error_message code)))
  in
  { get; put; delete; with_lease }

(* ──── tests ──── *)

let%fixture in_a_new_folder_ test =
  let top = Filename.temp_dir "paw-store" "" in
  let rec remove path =
    if Sys.is_directory path then (Array.iter (fun name -> remove (Filename.concat path name)) (Sys.readdir path); Sys.rmdir path) else Sys.remove path
  in
  Fun.protect ~finally:(fun () -> remove top) (fun () -> test (Filename.concat top "of/a/new/machine"))

let%test_unit "each kind keeps what it is given, and gives a lease to one at a time" =
  let same what store =
    Hunt_unit.check (what ^ ": nothing at first") (store.get "a/key" = None);
    store.put "a/key" "one";
    store.put "a/key" "two";
    Hunt_unit.check (what ^ ": the last one") (store.get "a/key" = Some "two" && store.get "another" = None);
    let inner = ref true and other = ref false in
    let outer = store.with_lease "a/key" (fun () -> inner := store.with_lease "a/key" ignore; other := store.with_lease "another" ignore) in
    Hunt_unit.check (what ^ ": one lease of a key") (outer && (not !inner) && !other && store.with_lease "a/key" ignore);
    store.delete "a/key";
    store.delete "a/key";
    Hunt_unit.check (what ^ ": gone") (store.get "a/key" = None)
  in
  same "memory" (memory ());
  in_a_new_folder_ (fun dir -> same "file" (file ~dir))

let%test_unit "the folder is made with those above it when something is to be kept, and all of it is for its owner alone" =
  in_a_new_folder_ @@ fun dir ->
  let store = file ~dir and rights path = (Unix.stat path).st_perm in
  Hunt_unit.check "not before" (store.get "account.pem" = None && not (Sys.file_exists dir));
  store.put "account.pem" "secret";
  Hunt_unit.check "nobody else can read it" (rights dir = 0o700 && rights (Filename.dirname dir) = 0o700 && rights (Filename.concat dir "account.pem") = 0o600);
  Hunt_unit.check "nothing is left of how it was written" (Sys.readdir dir = [| "account.pem" |])
