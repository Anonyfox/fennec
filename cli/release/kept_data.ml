(* See kept_data.mli. *)

module Shapes = Fennec_pulse_sift.Shapes

let file = ".fennec/collections.txt"

type t = { from_before : string list; for_before : string list }

(* what a reader takes besides its own kind *)
let takes ~reader ~writer =
  reader = writer || reader = "anything"
  || match (reader, writer) with "float", "int" | "date", ("int" | "float") | "id", "text" -> true | _ -> false

let word rule = match String.index_opt rule ' ' with Some i -> (String.sub rule 0 i, String.sub rule (i + 1) (String.length rule - i - 1)) | None -> (rule, "")

(* the rules of a reader that a value may break which its writer lets through *)
let broken ~reader ~writer =
  let of_writer name = List.filter_map (fun rule -> let key, value = word rule in if key = name then Some value else None) writer in
  let is_kept rule =
    let name, value = word rule in
    let is_as_strict compare = List.exists (fun other -> compare (float_of_string other) (float_of_string value)) (of_writer name) in
    match name with
    | "min" | "min_len" | "min_items" -> is_as_strict ( >= )
    | "max" | "max_len" | "max_items" -> is_as_strict ( <= )
    | "one_of" -> true
    | _ -> List.mem rule writer
  in
  let known = List.filter_map (fun rule -> match word rule with "one_of", value -> Some value | _ -> None) reader in
  let others = if known = [] then [] else match of_writer "one_of" with [] -> [ "has to be one of " ^ String.concat ", " known ] | values -> List.filter_map (fun value -> if List.mem value known then None else Some ("does not know " ^ value)) values in
  others @ List.map (fun rule -> "asks for " ^ rule) (List.filter (fun rule -> not (is_kept rule)) reader)

let is_inside path = List.exists (fun outer -> String.starts_with ~prefix:outer path && String.length path > String.length outer && String.contains ".[{<" path.[String.length outer])

(* What this reader leaves out of what that writer writes. The same question both ways. *)
let left_out ~reader ~writer =
  let of_collection (name, fields) =
    match List.assoc_opt name writer with
    | None -> []
    | Some written ->
      let one (said, closed) (f : Shapes.field) =
        if is_inside f.path closed then (said, closed)
        else
          let say why = Printf.sprintf "%s.%s %s" name f.path why in
          match List.find_opt (fun (w : Shapes.field) -> w.path = f.path) written with
          | None -> ((if f.may_miss then said else say "has to be there" :: said), f.path :: closed)
          | Some w when not (takes ~reader:f.kind ~writer:w.kind) -> (say (Printf.sprintf "wants %s and gets %s" f.kind w.kind) :: said, f.path :: closed)
          | Some w ->
            let missing = if w.may_miss && not f.may_miss then [ say "has to be there" ] else [] in
            (List.rev_append (missing @ List.map say (broken ~reader:f.rules ~writer:w.rules)) said, closed)
      in
      List.rev (fst (List.fold_left one ([], []) fields))
  in
  List.concat_map of_collection reader

let compare ~before ~now = { from_before = left_out ~reader:now ~writer:before; for_before = left_out ~reader:before ~writer:now }

let%fixture between before now =
  let read fields = Shapes.of_text ("orders\n" ^ fields) in
  let t = compare ~before:(read before) ~now:(read now) in
  (t.from_before, t.for_before)

let%test "what is the same, or new with a default, or may be missing, is nothing" =
  let same = "  lines: list\n  lines[]: record\n  lines[].slug: text\n" in
  between same same = ([], []) && between same (same ^ "  note?: text\n") = ([], []) && compare ~before:[] ~now:(Shapes.of_text ("orders\n" ^ same)) = { from_before = []; for_before = [] }

let%test "a new field that has to be there is missing in every row, and one that is gone is missed by the version before" =
  between "" "  price: int\n" = ([ "orders.price has to be there" ], [])
  && between "  euros: float\n" "" = ([], [ "orders.euros has to be there" ])
  && between "  note?: text\n" "  note: text\n" = ([ "orders.note has to be there" ], [])

let%test "another kind, unless it is read all the same" =
  between "  n: text\n" "  n: int\n" = ([ "orders.n wants int and gets text" ], [ "orders.n wants text and gets int" ])
  && between "  n: int\n" "  n: float\n" = ([], [ "orders.n wants int and gets float" ])

let%test "of what is in something else only the outermost is told" =
  between "  a: record\n  a.b: text\n" "" = ([], [ "orders.a has to be there" ]) && between "  a: text\n" "  a: list\n  a[]: text\n" = ([ "orders.a wants list and gets text" ], [ "orders.a wants text and gets list" ])

let%test "values that one of both does not know" =
  between "  s: text\n    one_of open\n    one_of paid\n" "  s: text\n    one_of paid\n    one_of sent\n" = ([ "orders.s does not know open" ], [ "orders.s does not know sent" ])
  && between "  s: text\n" "  s: text\n    one_of paid\n" = ([ "orders.s has to be one of paid" ], [])

let%test "a rule that got stricter, and one that was let go" =
  between "  t: text\n    max_len 80\n" "  t: text\n    max_len 40\n" = ([ "orders.t asks for max_len 40" ], [])
  && between "  t: text\n    min_len 3\n" "  t: text\n" = ([], [ "orders.t asks for min_len 3" ])
  && between "  t: int\n    min 1\n" "  t: int\n    min 0\n" = ([], [ "orders.t asks for min 1" ])

let told t =
  let part head = function [] -> [] | several -> head :: List.map (( ^ ) "    ") several in
  match
    part "  Rows from before that this version leaves out wherever it reads, until a migration has changed them, or a default stands in:" t.from_before
    @ part "  Rows that this version writes and the one before leaves out, while both run and if you go back to it. In two releases, reading both first, nothing is left out:" t.for_before
  with
  | [] -> None
  | lines -> Some (String.concat "\n" lines)

let%test "a person is told both, or nothing" =
  told { from_before = []; for_before = [] } = None
  && match told { from_before = [ "orders.price has to be there" ]; for_before = [] } with Some said -> Hunt_unit.contains said "    orders.price has to be there" && not (Hunt_unit.contains said "one before leaves out") | None -> false

let before ~home =
  let of_git = Fennec_dev.Command.run [ "git"; "-C"; home; "show"; "HEAD:./" ^ file ] in
  if Fennec_dev.Command.succeeded of_git then Some (Shapes.of_text of_git.out)
  else match Util.read_file (Filename.concat home file) with text -> Some (Shapes.of_text text) | exception Sys_error _ -> None

let keep ~home text =
  let path = Filename.concat home file in
  Util.mkdir_p (Filename.dirname path);
  Out_channel.with_open_bin path (fun out -> output_string out text)

let%test "without git the file counts, and before the first release there is none" =
  Hunt_unit.with_files [] (fun home ->
      let first = before ~home in
      keep ~home "orders\n  _id: id\n";
      first = None && before ~home = Some [ ("orders", [ { path = "_id"; may_miss = false; kind = "id"; rules = [] } ]) ])
