(* bson_engine.ml — the BSON codec: the shape-directed read / write / size over {!Bson.t}. This IS
   Sift's encode/decode — one tree pass, no intermediate model. The [TBson] escape is the identity (the
   value already IS a {!Bson.t}). The validation / normalization / pretty interpreters live in
   {!Engine}; the combinator surface in {!Combinators}. *)

open Shape

let looks_like_oid s =
  String.length s = 24
  && (let ok = ref true in
      String.iter (fun c -> match c with '0' .. '9' | 'a' .. 'f' -> () | _ -> ok := false) s;
      !ok)

let type_name (b : Bson.t) =
  match b with
  | Bson.String _ -> "string"
  | Bson.Int _ -> "int"
  | Bson.Float _ -> "float"
  | Bson.Bool _ -> "bool"
  | Bson.Document _ -> "document"
  | Bson.Array _ -> "array"
  | Bson.Null -> "null"
  | Bson.Date _ -> "date"
  | Bson.Object_id _ -> "objectid"
  | _ -> "value"

let expected what got =
  fail ~code:"type"
    ~params:[ ("expected", what); ("got", type_name got) ]
    (Printf.sprintf "expected %s, got %s" what (type_name got))

(* coerce a submitted String to the inner leaf's natural Bson, so {!from_string} can re-decode it —
   numbers / bools / dates that arrived stringly (forms, query strings, lenient JSON). Non-leaf or
   unparseable values pass the String through, where the inner decoder rejects it with a typed error. *)
let rec coerce_string : type a. a shape -> string -> Bson.t =
 fun shape s ->
  match shape with
  | TInt -> ( match int_of_string_opt (String.trim s) with Some i -> Bson.Int i | None -> Bson.String s)
  | TFloat _ -> ( match float_of_string_opt (String.trim s) with Some f -> Bson.Float f | None -> Bson.String s)
  | TBool -> Bson.Bool (match String.lowercase_ascii (String.trim s) with "true" | "1" | "on" | "yes" -> true | _ -> false)
  | TDate -> ( match Int64.of_string_opt (String.trim s) with Some ms -> Bson.Date ms | None -> Bson.String s)
  | TCheck (_, _, _, inner) | TNorm (_, inner) | TCoerce inner -> coerce_string inner s
  | _ -> Bson.String s

(* a doc's keys indexed for O(1) field lookup (first occurrence wins, matching [List.assoc_opt]) *)
let index_of (kvs : (string * Bson.t) list) : (string, Bson.t) Hashtbl.t =
  let tbl = Hashtbl.create (max 4 (List.length kvs)) in
  List.iter (fun (k, v) -> if not (Hashtbl.mem tbl k) then Hashtbl.replace tbl k v) kvs;
  tbl

let rec read : type a. a shape -> Bson.t -> (a, error list) result =
 fun shape b ->
  match shape with
  | TString -> ( match b with Bson.String s -> Ok s | v -> expected "string" v)
  | TInt -> (
      match b with
      | Bson.Int i -> Ok i
      | Bson.Float f when Float.is_integer f -> Ok (int_of_float f)
      | v -> expected "int" v)
  | TFloat { allow_nonfinite } -> (
      match b with
      | Bson.Float f ->
          if (not allow_nonfinite) && not (Float.is_finite f) then fail "non-finite float" else Ok f
      | Bson.Int i -> Ok (float_of_int i)
      | v -> expected "float" v)
  | TBool -> ( match b with Bson.Bool x -> Ok x | v -> expected "bool" v)
  | TDate -> (
      match b with
      | Bson.Date ms -> Ok ms
      | Bson.Int i -> Ok (Int64.of_int i)
      | Bson.Float f when Float.is_integer f -> Ok (Int64.of_float f)
      | v -> expected "date" v)
  | TId -> (
      match b with
      | Bson.String s -> Ok s
      | Bson.Object_id s -> Ok s
      | v -> expected "id (string or objectid)" v)
  | TBson -> Ok b
  | TUnit -> ( match b with Bson.Null -> Ok () | v -> expected "null" v)
  | TList el -> (
      match b with
      | Bson.Array xs ->
          let oks, errs =
            List.fold_left
              (fun (oks, errs) (i, x) ->
                match read el x with
                | Ok v -> (v :: oks, errs)
                | Error es -> (oks, List.rev_append (List.map (at (string_of_int i)) es) errs))
              ([], [])
              (List.mapi (fun i x -> (i, x)) xs)
          in
          if errs = [] then Ok (List.rev oks) else Error (List.rev errs)
      | v -> expected "array" v)
  | TOption el -> (
      match b with Bson.Null -> Ok None | v -> ( match read el v with Ok x -> Ok (Some x) | Error e -> Error e))
  | TMap el -> (
      match b with
      | Bson.Document kvs ->
          let oks, errs =
            List.fold_left
              (fun (oks, errs) (k, v) ->
                match read el v with
                | Ok x -> ((k, x) :: oks, errs)
                | Error es -> (oks, List.rev_append (List.map (at k) es) errs))
              ([], []) kvs
          in
          if errs = [] then Ok (List.rev oks) else Error (List.rev errs)
      | v -> expected "document" v)
  | TCheck (_, _, _, inner) -> read inner b (* RAW phase: shape only; refinements run in run_checks *)
  | TNorm (f, inner) -> ( match read inner b with Ok v -> Ok (f v) | Error e -> Error e)
  | TConv (_inj, proj, inner) -> (
      match read inner b with
      | Ok v -> (
          match proj v with
          | Ok x -> Ok x
          | Error m -> (
              (* the conversion rejected the raw value; when the inner shape's own refinements (which
                 normally run in the later check phase) reject it too, THEY are the better report —
                 coded, hinted ([Sift.enum]'s one_of) — instead of the conversion's bare message *)
              match Engine.run_checks inner v with [] -> fail m | errs -> Error errs))
      | Error e -> Error e)
  | TObj o -> (
      (* RAW phase: build the record (missing/type errors); record-level checks run in run_checks,
         so a field's refinement failure can't mask a cross-field violation — all collect *)
      match b with Bson.Document kvs -> read_record o kvs | v -> expected "document" v)
  | TVariant { tag; cases } -> (
      match b with
      | Bson.Document kvs -> (
          match List.assoc_opt tag kvs with
          | Some (Bson.String k) -> (
              match List.find_opt (fun (Case c) -> c.name = k) cases with
              | Some (Case c) -> (
                  match read_record c.body kvs with Ok a -> Ok (c.inject a) | Error e -> Error (List.map (at k) e))
              | None -> fail (Printf.sprintf "unknown %s %S" tag k))
          | _ -> fail (Printf.sprintf "missing tag field %s" tag))
      | v -> expected "document" v)
  | TLazy l -> read (Lazy.force l) b
  | TCoerce inner -> ( match b with Bson.String s -> read inner (coerce_string inner s) | other -> read inner other)

(* decode a record from a doc's kvs: index the keys, then thread the constructor via the
   {!Shape.field_reader} (the record's [decode_src]) — so {!Shape.record_shape} carries no Bson-typed
   field and stays the single description that drives decode, encode, reflection and the rest. *)
and read_record : type r. r record_shape -> (string * Bson.t) list -> (r, error list) result =
 fun o kvs ->
  let idx = index_of kvs in
  o.decode_src
    {
      read_field =
        (fun f ->
          match Hashtbl.find_opt idx f.key with
          | Some v -> ( match read f.item v with Ok x -> Ok x | Error es -> Error (List.map (at f.key) es))
          | None -> ( match f.fallback with Some d -> Ok d | None -> Error [ mkerr ~code:"required" ~path:[ f.key ] "is required" ]));
    }

(* encode is TOTAL (a typed value always serializes); refinement checks belong to [Engine.run_checks] *)
let rec write : type a. a shape -> a -> Bson.t =
 fun shape v ->
  match shape with
  | TString -> Bson.String v
  | TInt -> Bson.Int v
  | TFloat _ -> Bson.Float v
  | TBool -> Bson.Bool v
  | TDate -> Bson.Date v
  | TId -> if looks_like_oid v then Bson.Object_id v else Bson.String v
  | TBson -> v
  | TUnit -> Bson.Null
  | TList el -> Bson.Array (List.map (write el) v)
  | TOption el -> ( match v with Some x -> write el x | None -> Bson.Null)
  | TMap el -> Bson.Document (List.map (fun (k, x) -> (k, write el x)) v)
  | TCheck (_, _, _, inner) -> write inner v
  | TNorm (f, inner) -> write inner (f v)
  | TConv (inj, _, inner) -> write inner (inj v)
  | TObj o -> Bson.Document (write_record o.members v)
  | TVariant { tag; cases } -> (
      let rec go = function
        | [] -> invalid_arg "Sift: variant value matches no declared case"
        | Case c :: rest -> (
            match c.project v with
            | Some a -> Bson.Document ((tag, Bson.String c.name) :: write_record c.body.members a)
            | None -> go rest)
      in
      go cases)
  | TLazy l -> write (Lazy.force l) v
  | TCoerce inner -> write inner v

(* encode a record from its members: each non-omitted field's [name -> write] in declaration order *)
and write_record : type r. r bound_field list -> r -> (string * Bson.t) list =
 fun members v ->
  List.filter_map (fun (Bound_field f) -> let x = f.get v in if f.omit x then None else Some (f.name, write f.shape x)) members

(* ---- encode-side sizing: the EXACT wire byte length of encoding a value, WITHOUT building it ----

   [size shape v] = String.length (Bson_wire.encode (write shape v)) — mirrors Bson_wire's value layout
   and {!write}'s tag choices (int32 vs int64 by range, oid vs string for an id, optional/opt_list
   omission via {!Shape.bound_field}'s [omit]). The free public capability AND the foundation the
   straight-to-buffer writer reuses (size once → allocate once → write a single pass). *)

let i32_min = Int32.to_int Int32.min_int (* jsoo-safe: no -2147483648 literal (would overflow a 32-bit int) *)
let i32_max = Int32.to_int Int32.max_int
let in_i32 n = n >= i32_min && n <= i32_max
let rec dec_len n = if n < 10 then 1 else 1 + dec_len (n / 10) (* decimal digits of a non-negative int (array indices), no alloc *)

(* bytes to encode a {!Bson.t} value (NOT its tag/key) — for the [TBson] escape hatch *)
let rec bson_size (b : Bson.t) : int =
  match b with
  | Bson.Null | Bson.Min_key | Bson.Max_key -> 0
  | Bson.Bool _ -> 1
  | Bson.Int n -> if in_i32 n then 4 else 8
  | Bson.Int64 _ | Bson.Float _ | Bson.Date _ | Bson.Timestamp _ -> 8
  | Bson.String s | Bson.Code s | Bson.Symbol s -> 4 + String.length s + 1
  | Bson.Object_id _ -> 12
  | Bson.Document fields -> bson_doc_size fields
  | Bson.Array xs -> bson_doc_size (List.mapi (fun i x -> (string_of_int i, x)) xs)
  | Bson.Binary { base64; _ } -> 5 + base64_decoded_length base64
  | Bson.Regex { pattern; options } -> String.length pattern + 1 + String.length options + 1
  | Bson.Code_with_scope (code, scope) -> 4 + (4 + String.length code + 1) + bson_doc_size scope
  | Bson.Decimal128 _ -> 16
(* the decoded byte count of a padded base64 string — arithmetic, no decode (and no base64 library in
   every client bundle): 3 bytes per 4 chars, minus the padding. A malformed string (length not a
   multiple of 4) counts as empty, as the old decode-or-"" did. *)
and base64_decoded_length s =
  let n = String.length s in
  if n = 0 || n mod 4 <> 0 then 0
  else (n / 4 * 3) - (if s.[n - 1] = '=' then 1 else 0) - (if s.[n - 2] = '=' then 1 else 0)
and bson_doc_size fields = List.fold_left (fun acc (k, v) -> acc + 1 + String.length k + 1 + bson_size v) 4 fields + 1

let rec size : type a. a shape -> a -> int =
 fun shape v ->
  match shape with
  | TString -> 4 + String.length v + 1
  | TInt -> if in_i32 v then 4 else 8
  | TFloat _ -> 8
  | TBool -> 1
  | TDate -> 8
  | TId -> if looks_like_oid v then 12 else 4 + String.length v + 1
  | TBson -> bson_size v
  | TUnit -> 0
  | TList el -> list_size el 0 4 v + 1
  | TOption el -> ( match v with Some x -> size el x | None -> 0)
  | TMap el -> List.fold_left (fun acc (k, x) -> acc + 1 + String.length k + 1 + size el x) 4 v + 1
  | TCheck (_, _, _, inner) -> size inner v
  | TNorm (f, inner) -> size inner (f v)
  | TConv (inj, _, inner) -> size inner (inj v)
  | TCoerce inner -> size inner v
  | TLazy l -> size (Lazy.force l) v
  | TObj o -> 4 + members_size o.members v + 1
  | TVariant { tag; cases } -> variant_size tag cases v

and list_size : type a. a shape -> int -> int -> a list -> int =
 fun el i acc -> function [] -> acc | x :: tl -> list_size el (i + 1) (acc + 1 + dec_len i + 1 + size el x) tl

and members_size : type r. r bound_field list -> r -> int =
 fun members r ->
  List.fold_left (fun acc (Bound_field f) -> let v = f.get r in if f.omit v then acc else acc + 1 + String.length f.name + 1 + size f.shape v) 0 members

and variant_size : type r. string -> r case list -> r -> int =
 fun tag cases v ->
  let rec go = function
    | [] -> invalid_arg "Sift: variant value matches no declared case"
    | Case c :: rest -> ( match c.project v with Some a -> 4 + (1 + String.length tag + 1 + (4 + String.length c.name + 1)) + members_size c.body.members a + 1 | None -> go rest)
  in
  go cases
