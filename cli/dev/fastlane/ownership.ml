(* See ownership.mli. Who broke what, decided in ONE place — the dev supervisor, the journal's only
   writer — so every agent's hook reads the same attribution.

   The pre-edit mark of each session appends {session, file} to writes.jsonl (an O_APPEND line, atomic
   for a short write). At every verdict the supervisor reads the writes that landed since the previous
   one and attributes:
   - a finding seen before keeps its owners (fixing something else nearby doesn't reassign it);
   - a NEW finding goes to the sessions that wrote ITS file in this window — else to those that wrote a
     file it READS (the dependency graph dune recorded: an .mli change breaks a caller elsewhere, and
     only the session that changed that .mli broke it) — else, when the graph can't place it, to every
     session that wrote anything — else to no one: an edit no session claimed (a human's, a shell's),
     which every session then sees, exactly as before sessions existed.
   The ledger keeps only the current findings: one fixed and later reintroduced is new again. *)

type t = {
  root : string;
  writes : string;
  mutable offset : int;
  ledger : (string, string list) Hashtbl.t;
}

let create ~dir ~root = { root; writes = Journal.writes_path ~dir; offset = 0; ledger = Hashtbl.create 16 }

(* workspace-relative, as dune names files (marks record the harness's absolute path) *)
let relative ~root file =
  let prefix = if String.ends_with ~suffix:"/" root then root else root ^ "/" in
  if String.starts_with ~prefix file then String.sub file (String.length prefix) (String.length file - String.length prefix) else file

(* the (session, file) writes appended since [t.offset]; [~consume] moves the offset past them *)
let read_writes ~consume t =
  match In_channel.with_open_bin t.writes (fun ic ->
    let len = In_channel.length ic |> Int64.to_int in
    if len <= t.offset then (t.offset, "")
    else (In_channel.seek ic (Int64.of_int t.offset); (len, really_input_string ic (len - t.offset))))
  with
  | exception Sys_error _ -> []
  | len, text ->
    if consume then t.offset <- len;
    String.split_on_char '\n' text
    |> List.filter_map (fun line ->
           match Yojson.Safe.from_string line with
           | `Assoc kv -> (
             match List.assoc_opt "session" kv, List.assoc_opt "file" kv with
             | Some (`String s), Some (`String f) when s <> "" -> Some (s, relative ~root:t.root f)
             | _ -> None)
           | _ -> None
           | exception Yojson.Json_error _ -> None)

let uniq l = List.sort_uniq String.compare l

let fresh_writes = read_writes ~consume:true
(* the files written since the last verdict — an anonymous write ([""]: a tool that named none) counts
   for attribution, never as a file to show *)
let pending_files t = uniq (List.filter (fun f -> f <> "") (List.map snd (read_writes ~consume:false t)))

let attribute ?(reads = fun _ -> []) t (findings : Finding.t list) =
  let writes = fresh_writes t in
  let writers = uniq (List.map fst writes) in
  let wrote file = uniq (List.filter_map (fun (s, f) -> if f = file then Some s else None) writes) in
  let wrote_read file =
    match reads file with
    | [] -> []
    | rs -> uniq (List.filter_map (fun (s, f) -> if List.mem f rs then Some s else None) writes)
  in
  let owned =
    List.map
      (fun (f : Finding.t) ->
        match Hashtbl.find_opt t.ledger f.key with
        | Some by -> { f with by }
        | None ->
          let by = match wrote f.file with [] -> (match wrote_read f.file with [] -> writers | ws -> ws) | ws -> ws in
          { f with by })
      findings
  in
  Hashtbl.reset t.ledger;
  List.iter (fun (f : Finding.t) -> Hashtbl.replace t.ledger f.key f.by) owned;
  owned

let%fixture with_ledger f =
  let dir = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "fennec-own-%d-%d" (Unix.getpid ()) (Random.bits ())) in
  Unix.mkdir dir 0o755;
  Fun.protect ~finally:(fun () -> Dirs.remove_tree dir) (fun () -> f dir (create ~dir ~root:"/ws"))

let%fixture write dir session file =
  Out_channel.with_open_gen [ Open_append; Open_creat ] 0o644 (Journal.writes_path ~dir) (fun oc ->
      Printf.fprintf oc "{\"session\":%s,\"file\":%s}\n" (Journal.json_escape session) (Journal.json_escape file))

let%fixture finding file msg = Finding.of_diagnostic ~file ~message:msg ~text:msg

(* end to end, through the real journal: two agents on one dev server, A breaks a.ml *)
let%test "two sessions on one dev: each hears its own break; the stop gate holds only the breaker, once [budget 250ms: a journal on disk]" =
  let dir = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "fennec-own-e2e-%d-%d" (Unix.getpid ()) (Random.bits ())) in
  Fun.protect ~finally:(fun () -> Dirs.remove_tree dir) @@ fun () ->
  let j = Journal.start ~dir ~root:"/ws" () (* status pid = this process ⇒ a live server *) in
  let own = create ~dir ~root:"/ws" in
  let edit s file = Printf.sprintf {|{"session_id":"%s","tool_name":"Edit","file_path":"%s"}|} s file in
  ignore (Journal.mark ~dir ~input:(edit "A" "/ws/a.ml"));
  ignore (Journal.mark ~dir ~input:(edit "B" "/ws/b.ml"));
  let fs = attribute own [ finding "a.ml" "Error: Unbound value x" ] in
  Journal.emit j ~kind:"build_failed" ~summary:"build failed · a.ml · last good build still serving\n\na.ml:3\nError: Unbound value x" ~findings:fs ();
  let has = Hunt_unit.contains in
  let a = Journal.feedback_text ~dir ~timeout:0.5 ~input:(edit "A" "/ws/a.ml") () in
  let b = Journal.feedback_text ~dir ~timeout:0.5 ~input:(edit "B" "/ws/b.ml") () in
  let stop s = Journal.stop_reason ~dir ~input:(Printf.sprintf {|{"session_id":"%s"}|} s) in
  has a "Unbound value x" && has b "not yours (another session's edits): 1 problem in a.ml" && not (has b "Unbound value x")
  (* a turn the user aborted is never continued — and that doesn't spend the session's one gate *)
  && Journal.stop_reason ~dir ~input:{|{"conversation_id":"A","status":"aborted"}|} = None
  && (match stop "A" with Some r -> has r "Unbound value x" | None -> false)
  && stop "A" = None && stop "B" = None

let%fixture by fs file = match List.find_opt (fun (f : Finding.t) -> f.file = file) fs with Some f -> f.by | None -> [ "?" ]

let%test "a new error goes to the session that wrote its file, not to a bystander" =
  with_ledger @@ fun dir t ->
  write dir "A" "/ws/a.ml";
  write dir "B" "/ws/b.ml";
  let fs = attribute t [ finding "a.ml" "E1"; finding "b.ml" "E2" ] in
  by fs "a.ml" = [ "A" ] && by fs "b.ml" = [ "B" ]

let%test "an error in a file nobody wrote goes to this window's writers (an .mli breaks a caller)" =
  with_ledger @@ fun dir t ->
  write dir "A" "/ws/a.mli";
  by (attribute t [ finding "caller.ml" "E" ]) "caller.ml" = [ "A" ]

let%test "a known error keeps its owner when another session's write comes next" =
  with_ledger @@ fun dir t ->
  write dir "A" "/ws/a.ml";
  ignore (attribute t [ finding "a.ml" "E" ]);
  write dir "B" "/ws/a.ml";
  by (attribute t [ finding "a.ml" "E" ]) "a.ml" = [ "A" ]

let%test "an error in a file nobody wrote goes to the session that changed what it reads, not to a bystander" =
  with_ledger @@ fun dir t ->
  write dir "A" "/ws/web/components/link.mli";
  write dir "B" "/ws/web/components/cart.ml";
  let reads = function "web/apps/shop/index.mlx" -> [ "web/apps/shop/index.mlx"; "web/components/link.mli" ] | _ -> [] in
  by (attribute ~reads t [ finding "web/apps/shop/index.mlx" "E" ]) "web/apps/shop/index.mlx" = [ "A" ]

let%test "pending_files names the window's writes without consuming them" =
  with_ledger @@ fun dir t ->
  write dir "A" "/ws/web/a.mlx";
  write dir "B" "/ws/web/a.mlx";
  write dir "B" "/ws/b.ml";
  pending_files t = [ "b.ml"; "web/a.mlx" ] && pending_files t = [ "b.ml"; "web/a.mlx" ]
  && by (attribute t [ finding "b.ml" "E" ]) "b.ml" = [ "B" ] && pending_files t = []

let%test "when the graph can't place an error, every writer still hears it" =
  with_ledger @@ fun dir t ->
  write dir "A" "/ws/a.mli";
  write dir "B" "/ws/b.ml";
  by (attribute ~reads:(fun _ -> []) t [ finding "c.ml" "E" ]) "c.ml" = [ "A"; "B" ]

let%test "an edit no session claimed leaves the error unowned (everyone sees it)" =
  with_ledger @@ fun _dir t -> by (attribute t [ finding "a.ml" "E" ]) "a.ml" = []

let%test "a fixed then reintroduced error is new again" =
  with_ledger @@ fun dir t ->
  write dir "A" "/ws/a.ml";
  ignore (attribute t [ finding "a.ml" "E" ]);
  ignore (attribute t []);
  write dir "B" "/ws/a.ml";
  by (attribute t [ finding "a.ml" "E" ]) "a.ml" = [ "B" ]
