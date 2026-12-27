(* A program of its own, or a copy of one that stands by. What did not begin in the ordinary way is made so [again] if nothing good is heard of it. *)
type 'a hand = Own of { it : Spawn.t; again : (unit -> 'a one) option } | Copy of { line : Unix.file_descr; again : unit -> 'a one }
and 'a one = { what : 'a; hand : 'a hand; said : Buffer.t }

type 'a t = { most : int; standing : Standing.t option; mutable running : 'a one list }
type ending = { ok : bool; said : string }

let create ?standing ~most () = { most; standing; running = [] }
let has_room t = List.length t.running < t.most
let is_empty t = t.running = []
let ear one = match one.hand with Own { it; _ } -> it.ear | Copy { line; _ } -> line

let listen_to what hand =
  let one = { what; hand; said = Buffer.create 16 } in
  Unix.set_nonblock (ear one);
  one

let start t what ~folder ?(settings = []) ?output ?begun words =
  (* it is opened in another folder than this one's *)
  let output = Option.map (fun file -> if Filename.is_relative file then Filename.concat (Unix.getcwd ()) file else file) output in
  let again () = listen_to what (Own { it = Spawn.start ~folder ~settings ?output words; again = None }) in
  let copy () = Option.bind t.standing (fun standing -> Standing.call standing ~folder ~settings ?output words) in
  let one =
    match begun with
    | Some it -> listen_to what (Own { it; again = Some again })
    | None -> match copy () with Some line -> listen_to what (Copy { line; again }) | None -> again ()
  in
  t.running <- one :: t.running

let waiting t = List.map ear t.running
let piece = Bytes.create 65536

let rec hear (one : _ one) =
  match Unix.read (ear one) piece 0 (Bytes.length piece) with
  | 0 | (exception Unix.Unix_error (ECONNRESET, _, _)) -> true
  | n -> Buffer.add_subbytes one.said piece 0 n; hear one
  | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) -> false
  | exception Unix.Unix_error (EINTR, _, _) -> hear one

let ended t =
  let over, running = List.partition hear t.running in
  t.running <- running;
  let end_of (one : _ one) =
    Unix.close (ear one);
    let said = Buffer.contents one.said in
    match one.hand with
    | Own { it; again } -> (
      match (Spawn.reap it, again) with
      | WEXITED 0, _ -> Some (one.what, { ok = true; said })
      | _, None -> Some (one.what, { ok = false; said })
      | _, Some again -> t.running <- again () :: t.running; None)
    | Copy { again; _ } -> (
      match Fur_copies.ending said with
      | Some { code; said } -> Some (one.what, { ok = code = 0; said })
      | None -> t.running <- again () :: t.running; None)
  in
  List.filter_map end_of (List.rev over)

let stop t unwanted =
  let over, running = List.partition (fun one -> unwanted one.what) t.running in
  t.running <- running;
  let end_ (one : _ one) =
    match one.hand with
    | Own { it; _ } -> Spawn.kill it
    | Copy { line; _ } -> Fur_copies.stop line (Buffer.contents one.said)
  in
  List.iter end_ over

let rec whole ?(said = Buffer.create 4096) line =
  match Unix.read line piece 0 (Bytes.length piece) with
  | 0 | (exception Unix.Unix_error (ECONNRESET, _, _)) -> Buffer.contents said
  | n -> Buffer.add_subbytes said piece 0 n; whole ~said line
  | exception Unix.Unix_error (EINTR, _, _) -> whole ~said line

let ask t ~folder words =
  match Option.bind t.standing (fun standing -> Standing.call standing ~folder ~settings:[] words) with
  | None -> Fun.const None
  | Some line -> fun () -> Option.map (fun (ending : Fur_copies.ending) -> ending.said) (Fur_copies.ending (Fun.protect ~finally:(fun () -> Unix.close line) (fun () -> whole line)))

let begin_ t ~folder program = Option.iter (fun standing -> Standing.begin_ standing (if Filename.is_relative program then Filename.concat folder program else program)) t.standing
let close t = stop t (Fun.const true); Option.iter Standing.close t.standing

let%test "several at once, each with what it said and how it ended [budget 500ms: starts programs]" =
  let t = create ~most:3 () in
  List.iter (fun (what, line) -> start t what ~folder:"/" [ "/bin/sh"; "-c"; line ]) [ ("slow", "sleep 5"); ("wrong", "pwd >&2; exit 3"); ("right", "true") ];
  let full = not (has_room t) in
  let rec all found = if List.length found = 2 then found else (ignore (Unix.select (waiting t) [] [] 2.); all (ended t @ found)) in
  let found = List.sort compare (all []) in
  stop t (( = ) "slow");
  full && found = [ ("right", { ok = true; said = "" }); ("wrong", { ok = false; said = "/\n" }) ] && is_empty t

let%test_unit "what stands by and does not answer is started [budget 2s: starts programs]" =
  Hunt_unit.with_files [ ("fur", "#!/bin/sh\n[ $1 = copies ] && exit 0\necho \"$@\"\necho said >&2\n") ] (fun folder ->
      let folder = Unix.realpath folder in
      let fur = Filename.concat folder "fur" and out = Filename.concat folder "out" in
      Unix.chmod fur 0o755;
      let t = create ~standing:(Standing.create ()) ~most:2 () in
      Fun.protect ~finally:(fun () -> close t) @@ fun () ->
      let once what =
        start t what ~folder ~output:out [ fur; "mlx"; what ];
        let rec go () = match ended t with [] -> ignore (Unix.select (waiting t) [] [] 2.); go () | all -> all in
        Hunt_unit.check what (go () = [ (what, { ok = true; said = "said\n" }) ] && In_channel.with_open_bin out In_channel.input_all = "mlx " ^ what ^ "\n")
      in
      List.iter once [ "a"; "b" ])
