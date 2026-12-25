(* What a view is made of, and how it is written as HTML. *)

type attr = Attr of string * string | Handler of string * (unit -> unit)

(* Every vnode but a text carries [mark], by which {!node} knows it from any other value there is. *)
type mark = int ref
let mark : mark = ref 0
type vnode =
  | Text of string
  | Raw of mark * string  (* verbatim markup — server-only escape hatch (templates, head injection) *)
  | Elem of { mark : mark; tag : string; key : string option; attrs : attr list; children : vnode list }
  | Fragment of mark * vnode list
  | Comp of mark * comp
and comp = { cid : string; ckey : string option; setup : unit -> (unit -> vnode) }

let text s = Text s
let raw s = Raw (mark, s)
let frag l = Fragment (mark, l)
let h ?key tag attrs children = Elem { mark; tag; key; attrs; children }
let comp ~cid ?key setup = Comp (mark, { cid; ckey = key; setup })
let on ev f = Handler (ev, f)
let attr k v = Attr (k, v)
let class_ v = Attr ("class", v)

(* what [string_of_int] gives, which asks printf on a server; in a browser it is the fast way *)
let int_text : int -> string =
  match Sys.backend_type with
  | Other _ -> string_of_int
  | Native | Bytecode ->
    fun n ->
      if n < 0 then string_of_int n
      else begin
        let rec digits n = if n < 10 then 1 else 1 + digits (n / 10) in
        let b = Bytes.create (digits n) in
        let rec put n i =
          Bytes.unsafe_set b i (Char.unsafe_chr (48 + (n mod 10)));
          if i > 0 then put (n / 10) (i - 1)
        in
        put n (Bytes.length b - 1);
        Bytes.unsafe_to_string b
      end

(* a number as markup writes it: 3 → "3", 2.5 → "2.5", 3. → "3" (never OCaml's "3."), nan/inf as JS *)
let number_text (f : float) =
  if Float.is_integer f && Float.abs f < 1e15 then
    if Float.abs f < 1e9 then int_text (int_of_float f) (* an int of the browser has 32 bits *) else Printf.sprintf "%.0f" f
  else if Float.is_nan f then "NaN"
  else if f = Float.infinity then "Infinity"
  else if f = Float.neg_infinity then "-Infinity"
  else
    (* up to three decimals, as a price has them: without printf, which takes ten times as long *)
    let n = f *. 1000. in
    if Float.is_integer n && Float.abs n < 1e9 then begin
      let n = int_of_float (Float.abs n) in
      let d = n mod 1000 in
      let digits, d = if d mod 100 = 0 then (1, d / 100) else if d mod 10 = 0 then (2, d / 10) else (3, d) in
      let d = int_text d in
      String.concat "" [ (if f < 0. then "-" else ""); int_text (n / 1000); "."; String.make (digits - String.length d) '0'; d ]
    end
    else Printf.sprintf "%.12g" f

(* an SVG number or length attribute — int | float | string, the same total coercion as [node] *)
let num (x : 'a) : string =
  let r = Obj.repr x in
  if Obj.is_int r then int_text (Obj.magic x)
  else if Obj.tag r = Obj.string_tag then (Obj.magic x : string)
  else if Obj.tag r = Obj.double_tag then number_text (Obj.magic x)
  else invalid_arg "Fur.num: an SVG number is an int, a float or a string"

(* ---- What stands between braces: {expr} ----
   A child is an int, a float, a string, a vnode or a list of these. OCaml has no type for that, so [node] looks at the
   value, and this is the one place where Fur does. Whatever is none of them is refused: a record is not read as if it were
   markup, and nothing but {!raw} gets into a page unescaped. What cannot be told apart is an int from a constant
   constructor: [None], [false] and [[]] are 0. The ppx therefore writes {!frag} around what it sees to be a list. *)
let not_a_child r =
  let what =
    if Obj.tag r = Obj.closure_tag then "a function (is an argument missing?)"
    else if Obj.tag r = 0 && Obj.size r = 1 then "a Some (match it, or use Option.value)"
    else if Obj.tag r = Obj.custom_tag then "an int64, an int32 or another number that has to be made a text first"
    else "a record, a tuple or a value of a type of your own (write the field, or make a text of it)"
  in
  invalid_arg ("Fur: {…} in markup is a text, a number, markup or a list of these, and this is " ^ what)

let rec node : 'a. 'a -> vnode = fun x ->
  let r = Obj.repr x in
  if Obj.is_int r then Text (int_text (Obj.magic x))
  else
    let tag = Obj.tag r in
    if tag = Obj.string_tag then Text (Obj.magic x)
    else if tag = Obj.double_tag then Text (number_text (Obj.magic x))
    else if tag > 4 || Obj.size r = 0 then not_a_child r
    else if Obj.field r 0 == Obj.repr mark then (Obj.magic x : vnode)
    else if tag = 0 && Obj.size r = 1 && is_text (Obj.field r 0) then (Obj.magic x : vnode)
    else if tag = 0 && Obj.size r = 2 then frag (nodes r r)
    else not_a_child r

and is_text r = (not (Obj.is_int r)) && Obj.tag r = Obj.string_tag

(* the list as it is, if all in it are vnodes already *)
and nodes whole r : vnode list =
  if Obj.is_int r then if r == Obj.repr 0 then [] else not_a_child whole
  else if Obj.tag r <> 0 || Obj.size r <> 2 then not_a_child whole
  else
    let first = Obj.field r 0 and others = Obj.field r 1 in
    let v = node first in
    let vs = nodes whole others in
    if Obj.repr v == first && Obj.repr vs == others then (Obj.obj r : vnode list) else v :: vs

(* the key of an element, an int or a string *)
let skey (x : 'a) : string =
  let r = Obj.repr x in
  if Obj.is_int r then int_text (Obj.magic x)
  else if is_text r then (Obj.magic x : string)
  else invalid_arg "Fur: a key is an int or a string"

(* JS-like list rendering order: each items (fun x -> …)  ==  items.map(x => …) *)
let each l f = List.map f l
let with_key k = function
  | Elem e -> Elem { e with key = Some k }
  | Comp (_, c) -> Comp (mark, { c with ckey = Some k })
  | v -> v
(* Flatten fragments AND coalesce adjacent text into one Text node. SSR serializes
   consecutive text (e.g. "iso — " ^ count ^ " todos") into a SINGLE DOM text node,
   so the client must present the same single child or hydration adoption desyncs. *)
let rec flatten l =
  let expanded = List.concat_map (function Fragment (_, xs) -> flatten xs | v -> [v]) l in
  let rec coalesce = function
    | Text a :: Text b :: rest -> coalesce (Text (a ^ b) :: rest)
    | x :: rest -> x :: coalesce rest
    | [] -> []
  in
  coalesce expanded

external eight : string -> int -> int64 = "%caml_string_get64u"

(* The first of the four special characters of [s] from [i] on, or its length. Eight are looked at together: a '"' is a '&' but for the bit 4,
   and a '<' is a '>' but for the bit 2, so two comparisons are enough. In a browser, where an int64 is slow, it is one by one. *)
let rec special s n i =
  if i = n then n else match String.unsafe_get s i with '<' | '>' | '&' | '"' -> i | _ -> special s n (i + 1)

let special : string -> int -> int -> int =
  match Sys.backend_type with
  | Bytecode | Other _ -> special
  | Native ->
    let rec eights s n i =
      if i + 8 > n then special s n i
      else
        let open Int64 in
        let v = eight s i in
        let quote = logxor (logor v 0x0404040404040404L) 0x2626262626262626L and angle = logxor (logor v 0x0202020202020202L) 0x3e3e3e3e3e3e3e3eL in
        let zero x = logand (sub x 0x0101010101010101L) (lognot x) in
        if equal (logand (logor (zero quote) (zero angle)) 0x8080808080808080L) 0L then eights s n (Stdlib.( + ) i 8) else special s n i
    in
    eights

(* The clean runs between special characters are copied whole, so text with nothing to escape, most of a page, costs one blit. *)
let escape_into b s =
  let n = String.length s in
  let rec go from =
    let i = special s n from in
    if i > from then Buffer.add_substring b s from (i - from);
    if i < n then begin
      Buffer.add_string b (match String.unsafe_get s i with '<' -> "&lt;" | '>' -> "&gt;" | '&' -> "&amp;" | _ -> "&quot;");
      go (i + 1)
    end
  in
  go 0

let escape s =
  let b = Buffer.create (String.length s + 16) in
  escape_into b s;
  Buffer.contents b
let is_void = function
  | "area" | "base" | "br" | "col" | "embed" | "hr" | "img" | "input" | "link" | "meta" | "source" | "track" | "wbr" -> true
  | _ -> false

(* ONE serializer. [style] is a per-element hook returning extra inline-style declarations to merge into
   the element — the seam the email inliner uses to flatten a stylesheet into [style=] attributes. The
   stylesheet decls go FIRST, so an explicit inline [style] (appended after) still wins per the cascade.
   Plain [to_html] passes a constant-[None] hook, so it serializes exactly as before. *)
let merge_style attrs extra =
  match extra with
  | None | Some "" -> attrs
  | Some s ->
    if List.exists (function Attr ("style", _) -> true | _ -> false) attrs then
      List.map (function Attr ("style", e) -> Attr ("style", s ^ ";" ^ e) | a -> a) attrs
    else Attr ("style", s) :: attrs

(* ONE pass into ONE buffer. (It used to build every element as a string from its children's strings,
   so each level of nesting copied its whole subtree again: allocation grew with page size times tree
   depth, and a 90 KB page spent its tail latency in the GC.) [style = None] skips building the
   per-element attribute list the hook would need. *)
let html_into b (style : (tag:string -> attrs:(string * string) list -> string option) option) v =
  let rec go = function
    | Text s -> escape_into b s
    | Raw (_, s) -> Buffer.add_string b s
    | Fragment (_, l) -> List.iter go l
    | Comp (_, c) -> go ((c.setup ()) ())   (* SSR: run setup + render once, no reactivity *)
    | Elem { tag; attrs; children; _ } ->
      let attrs =
        match style with
        | None -> attrs
        | Some style ->
          let plain = List.filter_map (function Attr (k, v) -> Some (k, v) | Handler _ -> None) attrs in
          merge_style attrs (style ~tag ~attrs:plain)
      in
      Buffer.add_char b '<'; Buffer.add_string b tag;
      List.iter (function
          | Attr (k, v) -> Buffer.add_char b ' '; Buffer.add_string b k; Buffer.add_string b "=\""; escape_into b v; Buffer.add_char b '"'
          | Handler _ -> ()) attrs;
      if is_void tag then Buffer.add_string b "/>"
      else begin
        Buffer.add_char b '>';
        List.iter go children;
        Buffer.add_string b "</"; Buffer.add_string b tag; Buffer.add_char b '>'
      end
  in
  go v

(* A page is written into the buffer of the page before on this domain, which has grown to its size: nothing is copied while it grows, and
   the GC has less to do. It is taken away meanwhile, since a page may render another one within. A huge one is not kept. *)
let paper : Buffer.t option ref Domain.DLS.key = Domain.DLS.new_key (fun () -> ref None)

let written write =
  let paper = Domain.DLS.get paper in
  let b = match !paper with Some b -> paper := None; b | None -> Buffer.create 4096 in
  write b;
  let html = Buffer.contents b in
  if String.length html <= 1_000_000 then (Buffer.clear b; paper := Some b);
  html

let html_with style v = written (fun b -> html_into b (Some style) v)
let to_html v = written (fun b -> html_into b None v)
let to_html_of make = to_html (make () ())   (* a component's setup () then render () → HTML, in one call *)
let to_html_styled ~style v = html_with style v

(* A full HTML document: the only thing to_html can't express is the doctype. A
   server-only template is just a vnode rooted at <html>; this renders it. *)
let document v = written (fun b -> Buffer.add_string b "<!doctype html>"; html_into b None v)
