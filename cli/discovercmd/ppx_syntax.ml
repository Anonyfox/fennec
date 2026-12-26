(* The ppx surface as discover items — the syntax a Fennec app writes that no [.mli] can describe
   ([let[@workflow]], [let[@cron "…"]], [[%q …]], [let%test], [[@@deriving collection]], …).

   A ppx documents each piece of syntax it accepts with a doc comment that LEADS with the syntax as
   code: [(** [let[@cron "0 3 * * *"] f () = …] runs [f] on a cron schedule … *)] — on the binding that
   declares it, or floating at the top level when the name is matched by hand. That leading code span
   is the item's example (its signature); the first syntax token in it is its head and path
   ([let[@cron]], [[%q]], [let%test], [[@@deriving collection]]), or without one the name that is written
   ([let access]); the doc is the doc.

   Drift is checked, not hoped against: {!declared} reads every name the ppx source ACCEPTS —
   [Attribute.declare "x"], [Extension.declare "x"], [Extension.V3.declare(_inline) "x"],
   [Deriving.add "x"], a local helper that forwards its argument to one of those ([flag "non_empty"]),
   and a hand-matched [Pstr_extension (({ txt = "x"; _ }, _), _)] — and the snapshot build fails on
   any accepted name its ppx left undocumented. *)

open Ppxlib
open Discover_model

let is_name_char = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '.' -> true | _ -> false

(* the balanced [ … ] code span a doc leads with, and the text after it *)
let leading_span doc =
  let doc = String.trim doc in
  let n = String.length doc in
  if n = 0 || doc.[0] <> '[' then None
  else
    let rec go i depth =
      if i >= n then None
      else
        match doc.[i] with
        | '[' -> go (i + 1) (depth + 1)
        | ']' when depth = 1 -> Some (String.sub doc 1 (i - 1), String.trim (String.sub doc (i + 1) (n - i - 1)))
        | ']' -> go (i + 1) (depth - 1)
        | _ -> go (i + 1) depth
    in
    go 0 0

(* every syntax token in a span, in order → (head, accepted name); longer markers are tried first *)
let heads_of span =
  let n = String.length span in
  let name_from i =
    let j = ref i in
    while !j < n && is_name_char span.[!j] do incr j done;
    String.sub span i (!j - i)
  in
  let markers = [ "let[@"; "[@@deriving "; "[@@"; "[%%"; "let%"; "[%"; "[@" ] in
  let rec scan i =
    if i >= n then []
    else
      match List.find_opt (fun m -> let l = String.length m in i + l <= n && String.sub span i l = m) markers with
      | Some m -> (
        match name_from (i + String.length m) with
        | "" -> scan (i + 1)
        | name ->
          let head = match m with "let[@" -> "let[@" ^ name ^ "]" | "let%" -> "let%" ^ name | m -> m ^ name ^ "]" in
          (head, name) :: scan (i + String.length m + String.length name))
      | None -> scan (i + 1)
  in
  match scan 0 with
  (* a name that the ppx gives a meaning to where it is written in a page: [let access = …] *)
  | [] when String.starts_with ~prefix:"let " span -> ( match name_from 4 with "" -> [] | name -> [ ("let " ^ name, name) ])
  | heads -> heads

(* ppxlib matches a declared [a.b] by its last segment too — [sift.name] is written [[@name …]] *)
let covers declared n = String.equal declared n || Filename.check_suffix declared ("." ^ n)

let doc_of_attrs attrs =
  List.find_map
    (fun (a : attribute) ->
      if a.attr_name.txt <> "ocaml.doc" && a.attr_name.txt <> "ocaml.text" then None
      else
        match a.attr_payload with
        | PStr [ { pstr_desc = Pstr_eval ({ pexp_desc = Pexp_constant (Pconst_string (s, _, _)); _ }, _); _ } ] -> Some s
        | _ -> None)
    attrs

type entry = { head : string; name : string; example : string; doc : string; line : int }

let ident_name e = match e.pexp_desc with Pexp_ident { txt; _ } -> Some (Longident.name txt) | _ -> None

let declaring f =
  match ident_name f with
  | Some ("Attribute.declare" | "Extension.declare" | "Extension.V3.declare" | "Extension.V3.declare_inline" | "Deriving.add")
    -> true
  | _ -> false

let first_string args = List.find_map (function Nolabel, { pexp_desc = Pexp_constant (Pconst_string (s, _, _)); _ } -> Some s | _ -> None) args

(** [declared str] — every syntax name the ppx source accepts (see the header). *)
let declared (str : structure) =
  (* helpers that forward their first parameter to a declaring call: [let flag name = Attribute.declare name …] *)
  let helpers =
    List.concat_map
      (fun (si : structure_item) ->
        match si.pstr_desc with
        | Pstr_value (_, vbs) ->
          List.filter_map
            (fun vb ->
              match (vb.pvb_pat.ppat_desc, vb.pvb_expr.pexp_desc) with
              | Ppat_var { txt = h; _ }, Pexp_function ({ pparam_desc = Pparam_val (Nolabel, None, { ppat_desc = Ppat_var { txt = p; _ }; _ }); _ } :: _, _, Pfunction_body body) -> (
                match body.pexp_desc with
                | Pexp_apply (f, (Nolabel, a) :: _) when declaring f && ident_name a = Some p -> Some h
                | _ -> None)
              | _ -> None)
            vbs
        | _ -> [])
      str
  in
  let names = ref [] in
  let it =
    object
      inherit Ast_traverse.iter as super

      method! expression e =
        (match e.pexp_desc with
         | Pexp_apply (f, args) when declaring f || (match ident_name f with Some h -> List.mem h helpers | None -> false) ->
           Option.iter (fun s -> names := s :: !names) (first_string args)
         | _ -> ());
        super#expression e

      (* a hand-matched extension: [Pstr_extension (({ txt = "optimistic"; _ }, …), _)] *)
      method! pattern p =
        (match p.ppat_desc with
         | Ppat_construct ({ txt = Lident ("Pstr_extension" | "Pexp_extension"); _ }, Some (_, arg)) -> (
           let rec record_txt (p : pattern) =
             match p.ppat_desc with
             | Ppat_record (fields, _) ->
               List.find_map (fun (({ txt; _ } : longident loc), (v : pattern)) -> match (txt, v.ppat_desc) with Lident "txt", Ppat_constant (Pconst_string (s, _, _)) -> Some s | _ -> None) fields
             | Ppat_tuple (x :: _) -> record_txt x
             | Ppat_alias (x, _) -> record_txt x
             | _ -> None
           in
           match record_txt arg with Some s -> names := s :: !names | None -> ())
         | _ -> ());
        super#pattern p
    end
  in
  it#structure str;
  List.sort_uniq compare !names

(* the text after the leading code span, as a description: its wrapped paragraphs unwrapped (the first
   line is the purpose a card shows), and the copula that joined it to the code dropped — "[x] is a typed
   query: …" describes [x] as "a typed query: …" *)
let description rest =
  let paragraphs =
    List.fold_left
      (fun acc line ->
        match (String.trim line, acc) with
        | "", [] :: _ -> acc
        | "", _ -> [] :: acc
        | l, p :: rest -> (l :: p) :: rest
        | l, [] -> [ [ l ] ])
      [ [] ] (String.split_on_char '\n' rest)
    |> List.filter (( <> ) []) |> List.rev_map (fun p -> String.concat " " (List.rev p))
  in
  let d = String.concat "\n\n" paragraphs in
  List.fold_left (fun d copula -> let l = String.length copula in if String.length d > l && String.sub d 0 l = copula then String.sub d l (String.length d - l) else d) d [ "is "; "are " ]

let%test "the description is unwrapped and drops the copula joining it to the code" =
  description "is a typed\n    query: filter by field.\n\n    Second paragraph." = "a typed query: filter by field.\n\nSecond paragraph."

(* every documented piece of syntax at a parsed ppx source's top level. The head is the token naming
   what the documented binding declares ([[%set …]] in an example that also shows [[%q …]]); a floating
   doc, which declares nothing itself, takes its first token. *)
let documented ~declares (str : structure) =
  List.filter_map
    (fun (si : structure_item) ->
      let doc =
        match si.pstr_desc with
        | Pstr_value (_, vb :: _) -> doc_of_attrs vb.pvb_attributes
        | Pstr_attribute a -> doc_of_attrs [ a ]
        | _ -> None
      in
      match Option.bind doc leading_span with
      | Some (example, rest) ->
        let tokens = heads_of example and own = declares si in
        let pick = match List.find_opt (fun (_, n) -> List.exists (fun d -> covers d n) own) tokens with Some t -> Some t | None -> List.nth_opt tokens 0 in
        Option.map
          (fun (head, name) -> { head; name; example = String.trim example; doc = description rest; line = si.pstr_loc.loc_start.pos_lnum })
          pick
      | None -> None)
    str

let first_sentence d =
  let d = String.concat " " (List.filter (( <> ) "") (String.split_on_char ' ' (String.map (function '\n' -> ' ' | c -> c) d))) in
  match String.index_opt d ':' , String.index_opt d '.' with
  | _, Some k when k > 0 -> String.sub d 0 k
  | _ -> d

let parse contents = match Parse.implementation (Lexing.from_string contents) with s -> Some s | exception _ -> None

(** [extract ~package ~library ~file ~contents] — the [Syntax] items documented in a ppx source, and the
    accepted names it left undocumented (the snapshot build fails on those). *)
let extract ~package ~library ~file ~contents : public_item list * evidence list * string list =
  match parse contents with
  | None -> ([], [], [])
  | Some str ->
    let docs = documented ~declares:(fun si -> declared [ si ]) str in
    let items =
      List.map
        (fun e ->
          { id = "syn:" ^ String.map (function ' ' -> '-' | c -> c) e.head; package; library; path = e.head; kind = Syntax;
            signature = Some e.example; doc = (if e.doc = "" then None else Some e.doc);
            source = Source_ref.make ~path:file ~line:e.line () })
        docs
    in
    (* the documented example is the syntax's own receipt, captioned with what it does — so a task
       phrased by intent ("schedule a nightly job") finds it, as a command's man examples are found *)
    let evidence =
      List.map
        (fun (i : public_item) ->
          let text = Option.value i.signature ~default:i.path in
          { id = Printf.sprintf "example:%s#%s" i.id (String.sub Digestif.SHA1.(to_hex (digest_string text)) 0 6); kind = Example;
            package; label = (match i.doc with Some d -> i.path ^ " — " ^ first_sentence d | None -> i.path); text; apis = [ i.id ];
            source = i.source })
        items
    in
    (items, evidence, List.filter (fun d -> not (List.exists (fun (e : entry) -> covers d e.name) docs)) (declared str))

let%test "the head is the token naming what the binding declares, not the first one shown" =
  let src = {|
(** [Pulse.update c ~where:[%q id = x] [%set status = Shipped]] a typed update. *)
let set_expander = Extension.declare "set" Extension.Context.expression p expand
|} in
  match extract ~package:"p" ~library:"l" ~file:"x.ml" ~contents:src with
  | [ i ], _, [] -> i.path = "[%set]"
  | _ -> false

let%fixture src =
  {|
(** [let[@cron "0 3 * * *"] nightly () = …] runs the function on a cron schedule. *)
let cron_attr = Attribute.declare "cron" Attribute.Context.value_binding p (fun s -> s)

let every_attr = Attribute.declare "every" Attribute.Context.value_binding p (fun s -> s)

let flag name = Attribute.declare name lc p ()

(** [text : string; [@non_empty]] rejects an empty string. *)
let a_non_empty = flag "non_empty"

let a_trim = flag "trim"

(** [[%q status = Open]] a typed query. *)
let q = Extension.declare "q" Extension.Context.expression p expand

(** [let%optimistic send room body = …] the client stub of a method. *)

let rewrite = function
  | Pstr_extension (({ txt = "optimistic"; _ }, PStr _), _) -> ()
  | _ -> ()
|}

let%fixture of_src () = extract ~package:"p" ~library:"l" ~file:"x.ml" ~contents:src

let%test "documented syntax becomes items: head, example, doc" =
  let items, _, _ = of_src () in
  let find h = List.find_opt (fun (i : public_item) -> i.path = h) items in
  (match find "let[@cron]" with
   | Some i -> i.signature = Some "let[@cron \"0 3 * * *\"] nightly () = …" && i.doc = Some "runs the function on a cron schedule." && i.id = "syn:let[@cron]"
   | None -> false)
  && Option.is_some (find "[@non_empty]") && Option.is_some (find "[%q]") && Option.is_some (find "let%optimistic")

let%test "the documented example is the syntax's own evidence, captioned with what it does" =
  let _, evidence, _ = of_src () in
  List.exists (fun (e : evidence) -> e.apis = [ "syn:let[@cron]" ] && e.label = "let[@cron] — runs the function on a cron schedule")
    evidence

let%test "a name that means something in a page is syntax too, and the marks in its example do not name it otherwise" =
  let head doc = match extract ~package:"p" ~library:"l" ~file:"x.ml" ~contents:(Printf.sprintf "(** %s who may open it. *)\nlet find = 1" doc) with [ i ], _, _ -> i.path | _ -> "" in
  head "[let access = signed_in]" = "let access" && head "[let access ~id = …]" = "let access" && head "[let%action add = …]" = "let%action"

let%test "every accepted name is read — direct declares, forwarding helpers, hand matches — and the gaps reported" =
  let _, _, undocumented = of_src () in
  undocumented = [ "every"; "trim" ]

(** [usage_token head] — what a use of the syntax looks like in source ([let[@cron] → "[@cron"],
    [[%q] → "[%q"], [let%test] → "let%test"]), for finding its evidence *)
let usage_token head =
  if String.starts_with ~prefix:"let%" head || String.starts_with ~prefix:"let " head then head
  else
    let h = if String.length head > 3 && String.sub head 0 3 = "let" then String.sub head 3 (String.length head - 3) else head in
    if String.length h > 0 && h.[String.length h - 1] = ']' then String.sub h 0 (String.length h - 1) else h

let%test "usage tokens are what a use looks like in source" =
  usage_token "let[@cron]" = "[@cron" && usage_token "[%q]" = "[%q" && usage_token "let%test" = "let%test"
  && usage_token "[@@deriving collection]" = "[@@deriving collection" && usage_token "let access" = "let access"
