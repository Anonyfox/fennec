(** The shape language — Pulse's foundation for saying what a value IS.

    One GADT type representation inside; plain combinators outside. From one declaration the
    framework derives: the codec (validating decode with path-collected errors), encode-side
    validation ({!validate} / {!encode_checked} — an invalid value cannot pass a write boundary),
    normalizers, derived pretty-printing ({!pp}/{!show}, nested), and the {!view} reflection that
    downstream renderers consume ($jsonSchema, OpenAPI, the admin UI) without this
    module knowing them.

    Refinements carry a machine-readable {!hint} (what a schema renderer can translate); an
    arbitrary {!check} is honestly app-side-only. Floats reject nan/inf by default. Options:
    absent OR null decode to [None]; [None] encodes by OMITTING the key (Mongo-idiomatic).
    Pure, bson-only, js_of_ocaml-safe — shared verbatim by server and browser.

    {[ type t = { id : string; title : string }
       let codec =
         Sift.(record (fun id title -> { id; title })
                |> field doc_id (fun t -> t.id)
                |> field (req "title" (non_empty (max_len 200 string))) (fun t -> t.title)
                |> seal)
       let bson = Sift.encode_checked codec { id = ""; title = "Buy milk" }   (* validates, then encodes *) ]}

    In practice [@@deriving collection] generates this codec (plus the typed [Fields] and the
    collection) straight from the record — write the type, not the builder. *)

(** {1 Errors} *)

(** One violation. [path] is where (field path, outermost first); [msg] is the human (English-default)
    message; [code] is a machine-readable rule id (["required"], ["type"], ["min_len"], ["max_len"],
    ["pattern"], ["one_of"], ["min"], ["max"], ["finite"], ["check"], …) and [params] its
    interpolation values (e.g. [[("n", "80")]]) — together they let a translator localize without
    re-parsing [msg]. Decoding/validation COLLECTS every violation (forms need the full list). *)
type error = { path : string list; msg : string; code : string; params : (string * string) list }

(** Build an error (the [code]/[params] default to empty) — for code producing its own violations. *)
val err : ?code:string -> ?params:(string * string) list -> string list -> string -> error

(** Re-render an error's [msg] through a translator (which reads its [code]/[params]/[path]) — the
    i18n hook: map a list of errors through [translate tr] before rendering/serializing. *)
val translate : (error -> string) -> error -> error

(** Render one error as [dotted.path: message] (just the message for a path-less error). *)
val error_to_string : error -> string

(** Render a list of errors, joined with ["; "]. *)
val errors_to_string : error list -> string

(** A value refused by its shape's checks, with every violation — what a typed collection write raises.
    ONE exception across layers: a form handler's submit re-renders the form with each error on its
    field, a route answers 422, a method a ["422"] error. *)
exception Invalid of error list

(** {1 The codec value} *)

(** The type representation — abstract here; reflect with {!view}. *)
type 'a shape

(** A codec — ABSTRACT: a shape plus its derived operations. The codec IS the shape; encode/decode are
    functions over it ({!to_bson}/{!decode}, {!to_json}/{!decode_json}). Reflect the representation
    with {!view}. *)
type 'a t

(** Structured decode: every violation, each with its field path. *)
val decode : 'a t -> Bson.t -> ('a, error list) result

(** {1 Encode} *)

(** The EXACT wire byte length of encoding [v] through the codec, WITHOUT building the bytes — equals
    [String.length] of the BSON the codec would emit. For pre-sizing a buffer, a Content-Length header,
    or a quota check. *)
val size : 'a t -> 'a -> int

(** RELAXED JSON encode — plain JSON (strings/numbers/[]/{}) straight from the value, no {!Bson.t} tree:
    what an HTTP API sends. Distinct from {!to_json_string}, which emits the bridge's CANONICAL extended
    JSON ([$numberInt]/[$oid]/[$date], lossless for BSON/mongosh interchange). Round-trips via
    {!decode_json} (an id reads back as a string, a date as a number — decode's coercions accept
    both). A non-finite float, which plain JSON cannot represent, is emitted as [null]. *)
val encode_json : 'a t -> 'a -> string

(** [json_of_bson v] — an untyped {!Bson.t} tree ([Bson.doc [ ("name", Bson.str n) ]]) as plain JSON,
    keys in order: the relaxed form {!encode_json} speaks, for a document built by hand. *)
val json_of_bson : Bson.t -> string

(** RELAXED JSON decode — parse plain JSON to a {!Bson.t} tree, then the same shape decode + checks as
    {!decode} (an id arrives as a string, a date as a number — the decode coercions accept both). The
    inverse of {!encode_json}; same path-collected errors as {!decode}; a parse failure is a
    [code:"json"] error. Distinct from {!of_json_string}, which accepts the extended-JSON dialect
    ([$oid]/[$date]) via the Bson bridge. *)
val decode_json : 'a t -> string -> ('a, error list) result

(** {1 Derived operations (SIFT-K6)} *)

(** Structural equality derived from the shape — monomorphic (not OCaml's polymorphic [=]): a record
    is equal field-by-field, a variant when same-case with equal bodies. *)
val equal : 'a t -> 'a -> 'a -> bool

(** Total ordering derived from the shape (lexicographic over fields / list elements; variants by case
    declaration order). Monomorphic. *)
val compare : 'a t -> 'a -> 'a -> int

(** A structural hash derived from the shape (monomorphic; combines field hashes). *)
val hash : 'a t -> 'a -> int

(** A sensible default/zero value from the shape: leaves zero out (["" / 0 / false / []]); a record is
    built from its fields' defaults (required fields get their leaf default); a variant takes its first
    case. For form initial values and fixtures. *)
val default : 'a t -> 'a

(** The minimal change from [old] to [new] for a document-shaped codec (record / map / variant), as a
    Mongo-style update: [set] are the fields that changed or appeared (with their new encoded value),
    [unset] are the fields that became absent (an optional gone to [None], an opt_list to [[]]). Maps
    straight onto a Mongo [$set]/[$unset] modifier and a DDP [changed]/[cleared] message — the
    reactive-sync / minimal-update primitive. *)
type delta = { set : (string * Bson.t) list; unset : string list }

(** [diff c old new] is the minimal {!delta} that turns [old] into [new]. *)
val diff : 'a t -> 'a -> 'a -> delta

(** Apply a {!delta} to a value — the inverse of {!diff}: [set] replaces/adds fields, [unset] removes
    them, then the result is decoded and validated. [patch c old (diff c old new) = Ok new]. The
    receiving side of reactive sync (apply a [$set]/[$unset] update to a typed value). *)
val patch : 'a t -> 'a -> delta -> ('a, error list) result

(** The top-level fields that the shape has and this encoding of a value has not: a [None], an empty [opt_list], what
    belongs to another case of a variant. A stored document has to lose them to be that value ({!Update.whole}). *)
val left_out : 'a t -> Bson.t -> string list

(** A random value conforming to the shape, for property testing — structural, with refinements met
    best-effort by rejection sampling (simple length/enum/range yes; a hard [pattern] or a record-level
    cross-field invariant may not be). Pure given the {!Random.State.t}, so a seeded state reproduces. *)
val arbitrary : 'a t -> Random.State.t -> 'a

(** Run every check against an in-memory value — the encode-side gate (writes validate), and the
    form-feedback primitive (same checks, synchronously, offline-capable). *)
val validate : 'a t -> 'a -> (unit, error list) result

(** {!validate} then [enc] — the one-call write boundary. *)
val encode_checked : 'a t -> 'a -> (Bson.t, error list) result

(** Derived pretty-printing — nested documents, lists, options, variants, all readable. *)
val pp : 'a t -> Format.formatter -> 'a -> unit

(** {!pp} to a string. *)
val show : 'a t -> 'a -> string

(** {1 JSON I/O}

    The shape is described once; {!encode_checked}/{!decode} speak BSON (the storage form), these speak
    JSON (the wire form for APIs) via the extended-JSON bridge — so DB shape = wire shape, no second
    serializer. Encode is total (mirrors the BSON encode); decode validates with the same
    path-collected errors as {!decode}.

    {[ let body = Sift.to_json_string Post.codec post   (* a JSON API response *)
       match Sift.of_json_string Post.codec request_body with Ok p -> … | Error es -> … ]} *)

(** Extended-JSON AST (re-exported), for composing with other JSON code. *)
module Json = Burrow_core.Json

(** Encode a value to a JSON AST (total). *)
val to_json : 'a t -> 'a -> Json.t

(** Decode + validate a value from a JSON AST. *)
val of_json : 'a t -> Json.t -> ('a, error list) result

(** Encode a value to a JSON string (total). *)
val to_json_string : 'a t -> 'a -> string

(** Decode + validate a value from a JSON string ([malformed JSON] error on a parse failure). *)
val of_json_string : 'a t -> string -> ('a, error list) result

(** TOTAL BSON encode (mirrors {!to_json}) — a typed value always serializes. The encode-side
    refinement gate is {!validate}/{!encode_checked}; decode is {!decode}. *)
val to_bson : 'a t -> 'a -> Bson.t

(** {1 Primitives} *)

(** A string. *)
val string : string t

(** An integer. Decode also accepts an integral float (the EJSON reality). *)
val int : int t (* accepts an integral Float (EJSON reality) *)

val float : float t
(** nan/inf are REJECTED (decode and validate) — silently storing them is how data rots. *)

val float_nonfinite : float t
(** The opt-out: a float that may carry nan/inf. *)

(** A boolean. *)
val bool : bool t

(** A date as milliseconds since the epoch, stored as a BSON date (decode also accepts integral numbers). *)
val date : int64 t (* Bson.Date, ms since epoch (also accepts integral numbers) *)

val id : string t
(** An [_id] value: accepts [String] or [ObjectId] (surfaced as the hex string); encodes as
    [ObjectId] when the value looks like one (24 hex chars), [String] otherwise. *)

(** The dynamic escape — an arbitrary raw {!Bson.t} value (any shape, untyped). The "any value" leaf;
    the deriver emits it for a [Bson.t]-typed record field. Reflects as opaque [V_bson]. *)
val bson : Bson.t t

(** The unit value, stored as null. *)
val unit : unit t

(** A list of elements of the given shape. *)
val list : 'a t -> 'a list t

(** An optional value; [None] is encoded as null. *)
val option : 'a t -> 'a option t

val str_map : 'a t -> (string * 'a) list t
(** A dynamic-key subdocument (Mongo dictionaries): each value checked by the element codec. *)

(** [conv proj inj c] maps a codec to another type ([proj] may reject). *)
val conv : ('a -> ('b, string) result) -> ('b -> 'a) -> 'a t -> 'b t

(** An arbitrary codec from closures (reflects as opaque [V_bson]). *)
val make : enc:('a -> Bson.t) -> dec:(Bson.t -> ('a, string) result) -> 'a t

(** [map to_ of_ c] — a total two-way transform of [c]'s decoded value ({!conv} without the fallible
    decode side). *)
val map : ('a -> 'b) -> ('b -> 'a) -> 'a t -> 'b t

(** Make decode ALSO accept a [String] and parse it to the leaf — for numbers / bools / dates that
    arrive stringly (HTML forms, query strings, lenient JSON). A native value still decodes directly,
    encoding is unchanged, and it reflects as the inner type (so schema / form rendering are unaffected).
    {[ Sift.(from_string (min_i 1 int)) (* accepts 5 or "5" *) ]} *)
val from_string : 'a t -> 'a t

(** A self-referential codec — trees, comment threads, nested menus. The [self] handed to [f] refers
    back to the whole codec and is forced lazily, so finite values terminate.
    {[ let rec tree = Sift.fix (fun tree ->
         seal (record (fun v kids -> { v; kids })
               |> field (req "v" string) (fun t -> t.v)
               |> field (opt_list "kids" tree) (fun t -> t.kids))) ]}
    Reflects as opaque ([V_bson]) — a finite {!view} can't unfold a cycle. *)
val fix : ('a t -> 'a t) -> 'a t

(** {1 Refinements and normalizers}

    Stackable — wrap as many as needed; violations collect. Named refinements carry a {!hint} a
    schema renderer translates (so mongod enforces them against foreign writers too); {!check} is
    arbitrary and app-side-only. Normalizers run BEFORE checks, on decode and encode alike.

    Every refinement takes [?msg] — the app's own words for a violation (its tone, its language) in
    place of the default ["must not be empty"]-style one; a form shows it under the field and the
    server refuses with it, so the UI and the server say the same thing. In a [[@@deriving model]]
    record the attribute carries it: [[@non_empty "Give the pack a name"]],
    [[@max_len (120, "Keep it under 120 characters")]], [[@one_of (["a"; "b"], "Pick a or b")]]. *)

(** [check ?msg ok c] — an arbitrary rule: a value [ok] rejects is a violation (["invalid value"], or [msg]). App-side only (no schema hint). *)
val check : ?msg:string -> ('a -> bool) -> 'a t -> 'a t

(** [min_len n] — a string of at least [n] characters. Characters are Unicode code points ("Über" is 4), as mongod's [$jsonSchema] counts them. *)
val min_len : ?msg:string -> int -> string t -> string t

(** [max_len n] — a string of at most [n] characters (code points, like {!min_len}). *)
val max_len : ?msg:string -> int -> string t -> string t

(** [non_empty] — a required string: [""] is a violation ([non_empty ~msg:"Give it a name" string]). *)
val non_empty : ?msg:string -> string t -> string t

val pattern : ?msg:string -> string -> string t -> string t
(** A deliberately PORTABLE matcher — anchors, classes, [+ * ? .], literals — the common subset
    that means the same here, in the browser, and in mongod's $jsonSchema dialect. *)

(** [one_of allowed] — the value must be one of [allowed] (["must be one of: …"], or [msg]). *)
val one_of : ?msg:string -> string list -> string t -> string t

(** A closed set of OCaml values — a variant of constant constructors — encoded as strings:
    {[ type status = Open | Closed
       let status = Sift.enum [ ("open", Open); ("closed", Closed) ] ]}
    Decode accepts exactly the names (else ["must be one of: open, closed"]); encode writes the
    value's name. It carries the [one_of] hint, so a [$jsonSchema] / form sees the same allowed set.
    [[@@deriving model]] on such a variant generates this (snake_case names, [[@name "x"]] to override). *)
val enum : (string * 'a) list -> 'a t

(** [email] — an email address: a local part, [@], a dotted domain ending in a 2+ letter TLD. *)
val email : ?msg:string -> string t -> string t

(** [url] — an absolute [http://] or [https://] URL without spaces. *)
val url : ?msg:string -> string t -> string t

(** [slug] — a URL slug: lowercase letters, digits and dashes. *)
val slug : ?msg:string -> string t -> string t

(** [trim] — normalizer: strip surrounding whitespace before checks, on decode and encode. *)
val trim : string t -> string t

(** [lowercase] — normalizer: lowercase the value before checks, on decode and encode. *)
val lowercase : string t -> string t

(** [min_i n] — an int of at least [n]. *)
val min_i : ?msg:string -> int -> int t -> int t

(** [max_i n] — an int of at most [n]. *)
val max_i : ?msg:string -> int -> int t -> int t

(** [positive_i] — an int greater than zero. *)
val positive_i : ?msg:string -> int t -> int t

(** [min_f x] — a float of at least [x]. *)
val min_f : ?msg:string -> float -> float t -> float t

(** [max_f x] — a float of at most [x]. *)
val max_f : ?msg:string -> float -> float t -> float t

(** [positive] — a float greater than zero. *)
val positive : ?msg:string -> float t -> float t

(** [non_negative] — a float of zero or more. *)
val non_negative : ?msg:string -> float t -> float t

(** [multiple_of step] — a float that is a whole multiple of [step] (prices in cents: [multiple_of 0.01]). *)
val multiple_of : ?msg:string -> float -> float t -> float t

(** [min_items n] — a list of at least [n]. *)
val min_items : ?msg:string -> int -> 'a list t -> 'a list t

(** [max_items n] — a list of at most [n]. *)
val max_items : ?msg:string -> int -> 'a list t -> 'a list t

(** [unique_items] — a list without duplicates. *)
val unique_items : ?msg:string -> 'a list t -> 'a list t

(** {1 Records — the builder (what the [@@fennec.collection] deriver targets)}

    {[ type t = { id : string; title : string; tags : string list }
       let codec =
         Sift.(record (fun id title tags -> { id; title; tags })
                |> field doc_id (fun t -> t.id)
                |> field (req "title" (min_len 3 string)) (fun t -> t.title)
                |> field (opt_list "tags" string) (fun t -> t.tags)
                |> seal) ]} *)

(** One declared field: wire name + shape (+ requiredness / default). *)
type 'a field

(** Required: missing or malformed collects an error naming the field. *)
val req : string -> 'a t -> 'a field

(** Optional: absent or [Null] → [None]; [None] encodes by omitting the key. *)
val opt : string -> 'a t -> 'a option field

(** A list that tolerates absence: absent → [[]]; [[]] encodes by omitting the key. *)
val opt_list : string -> 'a t -> 'a list field

(** Required-with-default: absent decodes to the default. *)
val dft : string -> 'a t -> 'a -> 'a field

(** The ["_id"] field ([req "_id" id]). *)
val doc_id : string field

(** [dot outer inner] navigates into an embedded record for a selector/modifier PATH: the result
    has the dotted wire name (e.g. ["author.name"]) and the LEAF's shape — so
    [Filter.eq (Sift.dot Fields.author Author.Fields.name) v] compile-checks both field names AND the
    value's type, purely value-level. Chains: [dot a (dot b c)] → ["a.b.c"]. *)
val dot : _ field -> 'a field -> 'a field

(** {2 Field accessors — what the collection vocabulary (Filter/M/Index) builds on} *)

(** The field's wire name (the dotted path for a {!dot} field). *)
val field_name : 'a field -> string

(** Encode a value as this field stores it (checks/norms/convs respected). *)
val field_enc : 'a field -> 'a -> Bson.t

(** Encode ONE element of a list field (for [$push]-style modifiers). *)
val field_elem_enc : 'a list field -> 'a -> Bson.t

(** What a document without the field is read as: [None] of an {!opt}, [[]] of an {!opt_list}, the default of a {!dft}.
    Nothing, if the field is required. *)
val field_absent : 'a field -> 'a option

(** Whether the value is stored by leaving the field out: a [None], an empty {!opt_list}. *)
val field_left_out : 'a field -> 'a -> bool

(** Whether a document may be without a value there: an {!opt}, an {!opt_list}, and by {!dot} all that lies in one. *)
val field_may_miss : 'a field -> bool

(** Run the field's own checks against a value (errors carry the field name). *)
val field_validate : 'a field -> 'a -> (unit, error list) result

(** The same for ONE element of a list field. How many there may be is not asked. *)
val field_elem_validate : 'a list field -> 'a -> (unit, error list) result

(** Decode ONE field out of a document (raw decode + the field's checks) — the projection
    primitive: read a projected slice without ever constructing the full record. *)
val field_get : 'a field -> Bson.t -> ('a, error list) result

(** A record codec under construction: ['r] is the record, ['k] the constructor still awaiting fields. *)
type ('r, 'k) builder

(** Start a record codec from its constructor function. *)
val record : 'k -> ('r, 'k) builder

(** Add the next field: its descriptor and its getter. *)
val field : 'a field -> ('r -> 'a) -> ('r, 'a -> 'k) builder -> ('r, 'k) builder

(** A record-level (cross-field) check, e.g. [checking (fun t -> t.starts < t.ends) "starts must precede ends"]. *)
val checking : ('r -> bool) -> string -> ('r, 'k) builder -> ('r, 'k) builder

(** Finish a record codec once every constructor argument has a field. *)
val seal : ('r, 'r) builder -> 'r t

(** {1 Variants — tagged unions over a discriminator field (Mongo's polymorphic-document idiom)}

    {[ type shape = Circle of { r : float } | Rect of { w : float; h : float }
       let codec = Sift.(variant ~tag:"kind"
         [ case "circle" (record (fun r -> Circle { r }) |> field (req "r" float) (function Circle c -> c.r | _ -> 0.))
             ~inj:Fun.id ~proj:(function Circle _ as v -> Some v | _ -> None); ... ]) ]}

    Decode reads the tag and dispatches; encode writes the tag plus the case's fields. Exhaustive
    matching on the OCaml side is the point. *)

(** One case of a {!variant}. *)
type 'r vcase

(** [case tag fields ~inj ~proj] is the variant case written with discriminator [tag]: [inj] wraps the
    decoded case into the variant, [proj] extracts it ([None] for other cases). *)
val case : string -> ('a, 'a) builder -> inj:('a -> 'r) -> proj:('r -> 'a option) -> 'r vcase

(** A tagged union over the discriminator field [tag]. *)
val variant : tag:string -> 'r vcase list -> 'r t

(** {1 Tuple-style records — the STAGED decoder}

    [objN] read all N fields then apply [make] to all at once (a single application, no incremental
    currying), building a direct decoder. Same value + errors as the builder, but ~2x faster / ~5x less
    allocation on decode — this is what [@@deriving collection/model] emits for arity ≤ 8. *)

(** A one-field record (staged decoder). *)
val obj1 : 'a field -> make:('a -> 'r) -> split:('r -> 'a) -> 'r t

(** A two-field record (staged decoder). *)
val obj2 : 'a field -> 'b field -> make:('a -> 'b -> 'r) -> split:('r -> 'a * 'b) -> 'r t

(** A three-field record (staged decoder). *)
val obj3 :
  'a field -> 'b field -> 'c field -> make:('a -> 'b -> 'c -> 'r) -> split:('r -> 'a * 'b * 'c) -> 'r t

(** A four-field record (staged decoder). *)
val obj4 :
  'a field ->
  'b field ->
  'c field ->
  'd field ->
  make:('a -> 'b -> 'c -> 'd -> 'r) ->
  split:('r -> 'a * 'b * 'c * 'd) ->
  'r t

(** A five-field record (staged decoder). *)
val obj5 :
  'a field -> 'b field -> 'c field -> 'd field -> 'e field ->
  make:('a -> 'b -> 'c -> 'd -> 'e -> 'r) ->
  split:('r -> 'a * 'b * 'c * 'd * 'e) ->
  'r t

(** A six-field record (staged decoder). *)
val obj6 :
  'a field -> 'b field -> 'c field -> 'd field -> 'e field -> 'f field ->
  make:('a -> 'b -> 'c -> 'd -> 'e -> 'f -> 'r) ->
  split:('r -> 'a * 'b * 'c * 'd * 'e * 'f) ->
  'r t

(** A seven-field record (staged decoder). *)
val obj7 :
  'a field -> 'b field -> 'c field -> 'd field -> 'e field -> 'f field -> 'g field ->
  make:('a -> 'b -> 'c -> 'd -> 'e -> 'f -> 'g -> 'r) ->
  split:('r -> 'a * 'b * 'c * 'd * 'e * 'f * 'g) ->
  'r t

(** An eight-field record (staged decoder). *)
val obj8 :
  'a field -> 'b field -> 'c field -> 'd field -> 'e field -> 'f field -> 'g field -> 'h field ->
  make:('a -> 'b -> 'c -> 'd -> 'e -> 'f -> 'g -> 'h -> 'r) ->
  split:('r -> 'a * 'b * 'c * 'd * 'e * 'f * 'g * 'h) ->
  'r t

(** {1 Introspection — the reflection renderers consume}

    Pure data: a schema renderer (the collection lib's $jsonSchema), OpenAPI, or an admin UI walks
    this without the GADT ever crossing the library boundary. *)

(** The renderable half of a refinement. [H_none] = an arbitrary check (app-side-only, honestly). *)
type hint =
  | H_none
  | H_min_len of int
  | H_max_len of int
  | H_pattern of string
  | H_enum of string list
  | H_min of float
  | H_max of float
  | H_multiple_of of float
  | H_min_items of int
  | H_max_items of int
  | H_unique_items

(** The structural shape of a codec, as plain data. *)
type view =
  | V_string
  | V_int
  | V_float
  | V_bool
  | V_date
  | V_id
  | V_bson
  | V_unit
  | V_list of view
  | V_option of view
  | V_map of view
  | V_check of hint * view
  | V_obj of (string * bool * view) list (* name, required, shape *)
  | V_variant of string * (string * (string * bool * view) list) list (* tag, cases *)

(** The {!view} of a codec: its structural shape, as plain data. *)
val view : 'a t -> view

(** The structural {!view} of one field's shape — a form renderer reads the leaf kind + refinement
    {!hint}s from it to infer the input type and emit HTML5 constraint attributes
    ([required]/[maxlength]/[min]/[pattern]…) without touching the GADT. *)
val field_view : 'a field -> view

(** Whether this field is required (drives the [required] attribute). *)
val field_required : 'a field -> bool

(** {1 Positional parameter lists (DDP method params)} *)

(** A positional parameter list's wire codec — ABSTRACT (build with {!a0}/{!a1}/{!a2}/{!a3}); the
    method layer marshals through {!encode_args}/{!decode_args}. *)
type 'a args

(** Encode a parameter tuple to the BSON wire list (the call side). *)
val encode_args : 'a args -> 'a -> Bson.t list

(** Decode a BSON wire param list back to the parameter tuple (the handler side); error is rendered. *)
val decode_args : 'a args -> Bson.t list -> ('a, string) result

(** No parameters. *)
val a0 : unit args

(** One parameter. *)
val a1 : 'a t -> 'a args

(** Two parameters. *)
val a2 : 'a t -> 'b t -> ('a * 'b) args

(** Three parameters. *)
val a3 : 'a t -> 'b t -> 'c t -> ('a * 'b * 'c) args
