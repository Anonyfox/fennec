type change = { from : int; length : int; to_ : int; new_length : int }

(* [changes] in order; [lines] is where each line of the source begins *)
type t = { changes : change array; lines : int array }

let make source changes =
  let lines = ref [ 0 ] in
  String.iteri (fun i c -> if c = '\n' then lines := (i + 1) :: !lines) source;
  { changes = Array.of_list changes; lines = Array.of_list (List.rev !lines) }

let is_unchanged t = Array.length t.changes = 0

(* the last of [n] things that begins at or before a place, or -1 *)
let last_before n begins place =
  let rec search low high =
    if high - low <= 1 then low
    else
      let middle = (low + high) / 2 in
      if begins middle <= place then search middle high else search low middle
  in
  search (-1) n

(* Behind a change everything is shifted by the same. Inside of one there is no matching place, but its two ends match. *)
let across changes ~begins ~length ~other ~other_length place =
  match last_before (Array.length changes) (fun i -> begins changes.(i)) place with
  | -1 -> place
  | i ->
    let c = changes.(i) in
    let into = place - begins c in
    if into < length c then other c + min into (other_length c) else other c + other_length c + into - length c

let source_offset t =
  across t.changes ~begins:(fun c -> c.to_) ~length:(fun c -> c.new_length) ~other:(fun c -> c.from) ~other_length:(fun c -> c.length)

let read_offset t =
  across t.changes ~begins:(fun c -> c.from) ~length:(fun c -> c.length) ~other:(fun c -> c.to_) ~other_length:(fun c -> c.new_length)

(* a place that nobody wrote, as [Location.none] is, has no other *)
let in_source t (p : Lexing.position) =
  if p.pos_cnum < 0 || is_unchanged t then p
  else
    let pos_cnum = source_offset t p.pos_cnum in
    let line = last_before (Array.length t.lines) (fun i -> t.lines.(i)) pos_cnum in
    { p with pos_cnum; pos_lnum = line + 1; pos_bol = t.lines.(line) }

let as_read t (p : Lexing.position) = if p.pos_cnum < 0 || is_unchanged t then p else { p with pos_cnum = read_offset t p.pos_cnum }
