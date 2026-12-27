type t = { server : Side.t; browser : Side.t; pool : Side.pool; root : string; mutable since : float option; mutable is_behind : bool; mutable missed : string list }
type answer = { wrong : Side.wrong list; server : string list; browser : string list; ms : float }

let cores = max 2 (Domain.recommended_domain_count ())

let create (places : Side.places) ~ask =
  let pool = Pool.create ~most:cores in
  (* dune is asked once for both *)
  let answers = Hashtbl.create 2 in
  let ask targets = match Hashtbl.find_opt answers targets with Some said -> said | None -> let said = ask targets in Hashtbl.replace answers targets said; said in
  let side context = Side.create places ~context ~ask ~pool in
  let server = side "default" in
  { server; browser = side "browser"; pool; root = places.root; since = None; is_behind = false; missed = [] }

let step_both (t : t) = Side.step t.server; Side.step t.browser

let save (t : t) files =
  let read file = (file, match In_channel.with_open_bin (Filename.concat t.root file) In_channel.input_all with text -> Some text | exception Sys_error _ -> None) in
  let files = List.map read files in
  let is_known file = Side.knows t.server file && Side.knows t.browser file in
  if t.is_behind || not (List.for_all is_known files) then begin
    t.is_behind <- true;
    t.missed <- List.map fst files @ t.missed;
    `Unknown
  end
  else begin
    if t.since = None then t.since <- Some (Unix.gettimeofday ());
    Side.save t.server files;
    Side.save t.browser files;
    step_both t;
    `Begun
  end

let waiting t = Pool.waiting t.pool
let is_working t = t.since <> None
let is_behind t = t.is_behind

let step (t : t) =
  List.iter (fun ((context, task), ending) -> Side.heard (if context = "default" then t.server else t.browser) task ending) (Pool.ended t.pool);
  step_both t;
  match t.since with
  | Some since when Side.is_done t.server && Side.is_done t.browser ->
    t.since <- None;
    let on_server = Side.wrong t.server in
    let also = List.filter (fun wrong -> not (List.mem wrong on_server)) (Side.wrong t.browser) in
    let made side = List.map (Side.compiled side) (Side.made side) in
    Some { wrong = on_server @ also; server = made t.server; browser = made t.browser; ms = (Unix.gettimeofday () -. since) *. 1000. }
  | _ -> None

let agrees (t : t) =
  let missed = List.sort_uniq compare t.missed in
  t.is_behind <- false;
  t.missed <- [];
  let compared = List.concat_map (Side.agrees ~missed) [ t.server; t.browser ] in
  (* what still runs is about files that dune has built since *)
  t.since <- None;
  step_both t;
  compared
