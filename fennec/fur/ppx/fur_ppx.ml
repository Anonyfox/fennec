open Ppxlib
let scope_of css = "fur-" ^ String.sub (Digest.to_hex (Digest.string css)) 0 6
let module_scope = ref None
(* TRUE only while transforming a [.mlx] file. The fur.ppx is also attached to plain [.ml]
   libraries (fennec.fur core, the sift ppx_rules, …) for inline tests — and THOSE files use
   real OCaml refs ([!current], [!batch_depth], …). The [!s] read sugar must therefore fire
   ONLY in [.mlx] source, where signals (not refs) are the idiom; on [.ml] [!] keeps its deref
   meaning. The JSX/`<script setup>`/param sugars are already self-gating (they key off [@JSX]
   nodes / a `view` binding, which only [.mlx] produces), so only the bang rewrite needs this. *)
let in_mlx = ref false
let starts_with p s = String.length s >= String.length p && String.sub s 0 (String.length p) = p
let dash s = String.map (fun c -> if c = '_' then '-' else c) s
let lid_str f = match f.pexp_desc with
  | Pexp_ident { txt; _ } -> Some (String.concat "." (Longident.flatten_exn txt)) | _ -> None
let head c = match c.pexp_desc with Pexp_apply (f, _) -> lid_str f | _ -> None
let list_heads =
  [ "each"; "Fur.each"; "List.map"; "List.mapi"; "List.rev_map"; "List.map2"; "List.filter_map"; "List.concat_map"; "List.concat"; "List.flatten"; "List.init"; "List.rev"; "Array.to_list" ]
(* an event attribute (onClick, onInput, …): on + UpperCase *)
let is_event name = String.length name > 2 && name.[0]='o' && name.[1]='n' && name.[2] >= 'A' && name.[2] <= 'Z'
(* handler sugar: wrap a unit statement in `fun () ->`, but leave real functions /
   function references untouched (onClick=(count += 1) vs onClick=(fun () -> …) / onClick=h) *)
let wrap_handler ~loc arg = match arg.pexp_desc with
  | Pexp_function _ | Pexp_ident _ -> arg   (* already a function / function reference *)
  | _ -> [%expr fun () -> [%e arg]]
(* Fur's own top-level combinators (Fur.frag, Fur.csrf_field, …) build vnodes; a submodule's function
   (Fur.Time.date, Fur.Router.path, …) returns whatever it returns, so it takes the coercion like any
   other expression — {Fur.Time.date t} renders as text. *)
let is_vnode_head h =
  starts_with "Fur_html." h
  || (starts_with "Fur." h && String.length h > 4 && h.[4] >= 'a' && h.[4] <= 'z' && not (String.contains_from h 4 '.'))
  || (let n = String.length h in n >= 5 && String.sub h (n-5) 5 = ".make")
(* a child whose head is one of our own combinators is ALREADY a vnode: pass it through
   verbatim. This makes the desugar IDEMPOTENT — an explicit (node …) / (frag …) is not
   re-wrapped into Fur.node (node …). So the canonical migrated child `(expr)` and a
   hand-written `(node expr)` BOTH lower to a SINGLE `Fur.node expr` — and a stray
   hand-written `node`/`frag`/`text`/`raw` still compiles. *)
let is_passthrough_head h =
  is_vnode_head h || List.mem h [ "node"; "frag"; "text"; "raw"; "Fur.text"; "Fur.raw" ]
let rec list_elements e = match e.pexp_desc with
  | Pexp_construct ({ txt = Lident "[]"; _ }, None) -> Some []
  | Pexp_construct ({ txt = Lident "::"; _ }, Some { pexp_desc = Pexp_tuple [hd; tl]; _ }) ->
    (match list_elements tl with Some r -> Some (hd :: r) | None -> None)
  | _ -> None

(* What stands between braces, {expr}. A list, by the function that makes it, is one fragment, also when it is empty. What
   is markup already stays as it is. Any other value goes through {!Fur.node}, which makes a text of a number or a string.
   It goes by what the expression ends in, so each branch of a condition is a child of its own: one can be a text and the
   other an element, and an [if] without an [else] is nothing where its condition does not hold. *)
let rec wrap_child ~loc c =
  let inside = wrap_child ~loc in
  let is_list h = List.mem h list_heads in
  match c.pexp_desc with
  | Pexp_ifthenelse (cond, yes, no) ->
    let no = match no with Some no -> inside no | None -> [%expr Fur.frag []] in
    { c with pexp_desc = Pexp_ifthenelse (cond, inside yes, Some no) }
  | Pexp_match (v, cases) -> { c with pexp_desc = Pexp_match (v, List.map (fun case -> { case with pc_rhs = inside case.pc_rhs }) cases) }
  | Pexp_unreachable -> c
  | Pexp_let (rf, vbs, body) -> { c with pexp_desc = Pexp_let (rf, vbs, inside body) }
  | Pexp_sequence (first, last) -> { c with pexp_desc = Pexp_sequence (first, inside last) }
  | Pexp_open (o, body) -> { c with pexp_desc = Pexp_open (o, inside body) }
  | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "|>"; _ }; _ }, [ _; (Nolabel, last) ])
    when (match (lid_str last, head last) with Some h, _ | None, Some h -> is_list h | None, None -> false) -> [%expr Fur.frag [%e c]]
  | _ when list_elements c <> None -> (
    match list_elements c with Some es -> [%expr Fur.frag [%e Ast_builder.Default.elist ~loc (List.map inside es)]] | None -> c)
  | _ -> (
    match head c with
    | Some h when is_list h -> [%expr Fur.frag [%e c]]
    | Some h when is_passthrough_head h -> c
    | _ -> [%expr Fur.node [%e c]])

(* ---- elements: lowered straight to [Fur.h] from the spec table ----
   A JSX element's attributes are known at compile time, so it becomes [Fur.h tag [attrs] children]
   with each attribute coerced for its kind (int -> decimal, bool -> present-or-absent, event ->
   [Fur.on]) in the spec's canonical order, the data-/aria-/scope/spread tail last — the vnode
   [Fur_html] would build, with no per-element function, no 50-way option match per render, and none
   of its bytes in a client bundle. An attribute the element doesn't take is a compile error naming
   the element and what it does take. *)
(* edit distance, for "did you mean" on a mistyped attribute *)
let distance a b =
  let la = String.length a and lb = String.length b in
  let d = Array.init (la + 1) (fun i -> Array.init (lb + 1) (fun j -> if i = 0 then j else if j = 0 then i else 0)) in
  for i = 1 to la do
    for j = 1 to lb do
      let c = if Char.lowercase_ascii a.[i - 1] = Char.lowercase_ascii b.[j - 1] then 0 else 1 in
      d.(i).(j) <- min (min (d.(i - 1).(j) + 1) (d.(i).(j - 1) + 1)) (d.(i - 1).(j - 1) + c)
    done
  done;
  d.(la).(lb)

let lower_element ~loc tag ~key ~labeled ~tail ~children =
  let open Ast_builder.Default in
  let spec =
    match Fur_html_spec.find tag with
    | Some s -> s
    | None ->
      Location.raise_errorf ~loc "<%s> is not an HTML element fennec knows. For a component, use its module (<My_widget />); for a custom element, call Fur.h %S [ ... ] [ ... ] directly." tag tag
  in
  let accepted = Fur_html_spec.attrs spec in
  (* React spells events in camelCase (onKeyDown, onMouseEnter, onDoubleClick); the table's labels are
     onKeydown / onMouseenter / onDblclick. Accept an event under any casing, and React's onDoubleClick. *)
  let accepts n = List.exists (fun (a : Fur_html_spec.attr) -> a.label = n) accepted in
  (* React's camelCase for a dashed attribute: strokeWidth → stroke_width (the table's label) *)
  let snake n =
    let b = Buffer.create (String.length n + 4) in
    String.iter (fun c -> if Char.uppercase_ascii c = c && Char.lowercase_ascii c <> c then (Buffer.add_char b '_'; Buffer.add_char b (Char.lowercase_ascii c)) else Buffer.add_char b c) n;
    Buffer.contents b
  in
  let canonical name =
    if accepts name then name
    else if String.length name > 2 && String.sub name 0 2 <> "on" && accepts (snake name) then snake name
    (* …and for a one-word one: inputMode, tabIndex, readOnly, maxLength → the table's lowercase *)
    else if String.length name > 2 && String.sub name 0 2 <> "on" && accepts (String.lowercase_ascii name) then String.lowercase_ascii name
    else if String.length name > 2 && String.sub name 0 2 = "on" then
      let l = match String.lowercase_ascii name with "ondoubleclick" -> "ondblclick" | l -> l in
      match List.find_opt (fun (a : Fur_html_spec.attr) -> a.kind = Fur_html_spec.Event && String.lowercase_ascii a.label = l) accepted with
      | Some a -> a.label
      | None -> name
    else name
  in
  let labeled =
    List.map
      (fun (l, e) -> match l with Labelled n -> (Labelled (canonical n), e) | Optional n -> (Optional (canonical n), e) | Nolabel -> (l, e))
      labeled
  in
  List.iter
    (fun (label, (arg : expression)) ->
      let name = match label with Labelled n | Optional n -> n | Nolabel -> "" in
      if not (List.exists (fun (a : Fur_html_spec.attr) -> a.label = name) accepted) then begin
        let near =
          List.filter_map (fun (a : Fur_html_spec.attr) -> let d = distance name a.label in if d <= 2 then Some (d, a.label) else None) accepted
          |> List.sort compare
        in
        let hint = match near with (_, l) :: _ -> Printf.sprintf " Did you mean %s?" l | [] -> "" in
        Location.raise_errorf ~loc:arg.pexp_loc "<%s> has no attribute %s.%s Its own: %s (plus the global ones, the on* events, data_*/aria_* and attrs=)." tag name hint
          (match spec.own with [] -> "none" | own -> String.concat ", " (List.map (fun (a : Fur_html_spec.attr) -> a.label) own))
      end)
    labeled;
  (* cons each given attribute onto the tail, right to left, so the list reads in spec order *)
  let attrs_e =
    List.fold_right
      (fun (a : Fur_html_spec.attr) tl ->
        let given = List.find_opt (fun (l, _) -> (match l with Labelled n | Optional n -> n | Nolabel -> "") = a.label) labeled in
        let name = estring ~loc a.name in
        match given with
        | None -> tl
        | Some (label, v) -> (
          let value x = match a.kind with
            | Fur_html_spec.Str -> [%expr Fur.attr [%e name] [%e x]]
            | Int -> [%expr Fur.attr [%e name] (string_of_int [%e x])]
            | Num -> [%expr Fur.attr [%e name] (Fur.num [%e x])]
            | Event -> [%expr Fur.on [%e name] [%e x]]
            | Bool -> [%expr Fur.attr [%e name] [%e name]]
            | Booleanish -> [%expr Fur.attr [%e name] (if [%e x] then "true" else "false")]
          in
          match (label, a.kind) with
          | Optional _, Fur_html_spec.Bool -> [%expr match [%e v] with Some true -> [%e value v] :: [%e tl] | _ -> [%e tl]]
          | Optional _, _ -> [%expr match [%e v] with Some __fur_v -> [%e value [%expr __fur_v]] :: [%e tl] | None -> [%e tl]]
          | _, Fur_html_spec.Bool -> (
            match v.pexp_desc with
            | Pexp_construct ({ txt = Lident "true"; _ }, None) -> [%expr [%e value v] :: [%e tl]]
            | Pexp_construct ({ txt = Lident "false"; _ }, None) -> tl
            | _ -> [%expr if [%e v] then [%e value v] :: [%e tl] else [%e tl]])
          | _ -> [%expr [%e value v] :: [%e tl]]))
      accepted tail
  in
  let children = if spec.void then [%expr []] else children in
  match key with
  | Some k -> [%expr Fur.h ~key:[%e k] [%e estring ~loc spec.tag] [%e attrs_e] [%e children]]
  | None -> [%expr Fur.h [%e estring ~loc spec.tag] [%e attrs_e] [%e children]]

(* ---- islands: <M.island … /> ----
   A component that declared itself an island ([let island = Island.v __FILE__ codec make]) is embedded
   like any element: [<Oracle.island deck=(d) />] is [Fur.Island.render Oracle.island Oracle.{ deck = d }]
   — the attributes ARE the props record, so a missing or unknown field is OCaml's own record error.
   [props=(v)] passes a whole props value (a non-record codec); no attributes means [()] (Island.plain). *)
let lower_island ~loc modpath args =
  let open Ast_builder.Default in
  let fields =
    List.filter_map
      (fun (label, (arg : expression)) ->
        match label with
        | Labelled "children" | Optional "children" -> (
          match arg.pexp_desc with
          | Pexp_construct ({ txt = Lident "[]"; _ }, None) -> None
          | _ -> Location.raise_errorf ~loc:arg.pexp_loc "an island takes no children: pass what it shows as props")
        | Labelled n -> Some (n, arg)
        | Optional n -> Location.raise_errorf ~loc:arg.pexp_loc "island props are a record: ?%s cannot be optional here (make the field an option and pass it)" n
        | Nolabel -> None)
      args
  in
  let island = pexp_ident ~loc { txt = Ldot (modpath, "island"); loc } in
  let props =
    match fields with
    | [] -> [%expr ()]
    | [ ("props", v) ] -> v
    | fs when List.mem_assoc "props" fs ->
      Location.raise_errorf ~loc "props=(…) passes the whole props value; it cannot be combined with field attributes"
    | fs -> pexp_record ~loc (List.map (fun (n, v) -> ({ txt = Ldot (modpath, n); loc }, v)) fs) None
  in
  [%expr Fur.Island.render [%e island] [%e props]]

let expand ~loc e =
  let open Ast_builder.Default in
  match e.pexp_desc with
  | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Ldot (modpath, "island"); _ }; _ }, args) -> lower_island ~loc modpath args
  | Pexp_apply (f, args) ->
    let is_comp = (match f.pexp_desc with Pexp_ident { txt = Ldot (_, "createElement"); _ } -> true | _ -> false) in
    let children = ref None and labeled = ref [] and extra = ref [] and key = ref None and spread = ref [] in
    List.iter (fun (label, arg) -> match label with
      | (Labelled "children" | Optional "children") -> children := Some arg
      | (Labelled "key" | Optional "key") ->
        key := Some [%expr Fur.skey [%e arg]]         (* auto-coerce int/string keys *)
      (* attr-list SPREAD: [attrs=(expr)] on a plain element merges an [attr list] (e.g.
         [Form.input_attrs Fields.x] — codec-driven HTML5 attrs) into the element's attributes, like
         React's [{...spread}]. Last-wins is the DOM's own attribute semantics; we append AFTER the
         element's labeled attrs + the data-/aria-/scope extras, so an explicit [name=]/[value=] still
         takes precedence in source order via {!Fur_html}'s [?attrs] tail. On a component it stays a
         normal [Labelled "attrs"] prop (a component may legitimately take an [attrs] argument). *)
      | Labelled "attrs" when not is_comp -> spread := arg :: !spread
      | Labelled name when (not is_comp) && (starts_with "data_" name || starts_with "aria_" name) ->
        extra := [%expr Fur.attr [%e estring ~loc (dash name)] [%e arg]] :: !extra
      | Labelled name when (not is_comp) && is_event name ->
        labeled := (Labelled name, wrap_handler ~loc arg) :: !labeled  (* fun () -> sugar *)
      | (Labelled _ | Optional _) -> labeled := (label, arg) :: !labeled
      | Nolabel -> ()) args;
    let children0 = (match !children with Some c -> c | None -> [%expr []]) in
    let elems = list_elements children0 in
    let children_e = (match elems with Some es -> elist ~loc (List.map (wrap_child ~loc) es) | None -> children0) in
    (match f.pexp_desc with
     | Pexp_ident { txt = Ldot (modpath, "createElement"); _ } ->
       let make = pexp_ident ~loc { txt = Ldot (modpath, "make"); loc } in
       let child_arg = (match elems with Some [] -> [] | _ -> [ (Labelled "children", children_e) ]) in
       let call = pexp_apply ~loc make (List.rev !labeled @ child_arg @ [ (Nolabel, [%expr ()]) ]) in
       let cid = estring ~loc (String.concat "." (Longident.flatten_exn modpath)) in
       let setup = [%expr fun () -> [%e call]] in
       (match !key with
        | Some k -> [%expr Fur.comp ~cid:[%e cid] ~key:[%e k] [%e setup]]
        | None -> [%expr Fur.comp ~cid:[%e cid] [%e setup]])
     | Pexp_ident { txt = Lident "__frag"; _ } ->
       (* the fennec pre-pass rewrote a `<>…</>` fragment to the reserved element `<__frag>…</__frag>`;
          lower it to a bare {!Fur.frag} over its children — no tag, no attrs, no data-fur scope stamp. *)
       [%expr Fur.frag [%e children_e]]
     | Pexp_ident { txt = Lident tag; _ } ->
       (match !module_scope with Some sc -> extra := [%expr Fur.attr "data-fur" [%e estring ~loc sc]] :: !extra | None -> ());
       (* the element's static attrs (data-/aria-/scope) followed by every [attrs=] spread, in source
          order — so [Fur_html]'s [?attrs] tail carries [scope ++ input_attrs ++ …] after the labeled
          ones. With nothing spread this is byte-identical to the old [elist extra]. *)
       let attrs_e =
         List.fold_left (fun acc s -> [%expr [%e acc] @ [%e s]]) (elist ~loc (List.rev !extra)) (List.rev !spread)
       in
       lower_element ~loc tag ~key:!key ~labeled:(List.rev !labeled) ~tail:attrs_e ~children:children_e
     | _ -> e)
  | _ -> [%expr ()]

(* ---- [!s] read sugar (the fur.mli-promised alias for {!Fur.get}) ----
   In a Fur component a signal is read with [get s]; [!s] is the JSX/Svelte-flavoured
   shorthand. We rewrite ONLY the exact prefix application [! e] (one unlabeled argument) to
   the bare [get e] — bare, NOT [Fur.get], so it is byte-for-byte the SAME expansion as an
   explicit [(get s)] child (every [.mlx] consumer compiles with [-open Fur], the same open
   that already lets userland write [signal]/[get]/[set] unqualified). Emitting bare [get]
   also keeps the result a plain VALUE so {!wrap_child} still wraps it in [Fur.node]; a
   qualified [Fur.get] would be misread as an already-vnode head and dropped through unwrapped.

   The clash with OCaml's deref is type-SAFE, never silent: signals carry [-open Fur]'s
   [signal] type, so [!] on a real [ref] becomes [get (r : _ ref)] — a compile error, not a
   wrong read. Writes stay explicit ([set]/[update]/[+=]/[-=]); the MEMORY rule "never [:=] a
   signal" holds, and [.mlx] uses signals, not refs (see fur.mli). Any operator merely NAMED
   [!…] (a custom [!=]-style op) or [!] applied with labels is left untouched. Runs over every
   expression node, so it fires in a JSX child [(!count)], an attribute [value=(!draft)], and
   an ordinary expression alike. *)
let is_bang_get e = match e.pexp_desc with
  | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "!"; _ }; _ }, [ (Nolabel, _) ]) -> true
  | _ -> false
let bang_get ~loc e = match e.pexp_desc with
  | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "!"; _ }; _ }, [ (Nolabel, arg) ]) ->
    [%expr get [%e arg]]
  | _ -> e

(* ---- [s := v] write sugar (the symmetric partner of [!s] read) ----
   [get s] / [!s] reads a signal; [set s v] writes it. In a [.mlx] file we let the OCaml-native pair
   [!]/[:=] name both, so a signal reads and writes exactly like a ref would — [!count] and
   [count := !count + 1] — with no [get]/[set] noise in the markup. We rewrite ONLY the exact infix
   application [lhs := rhs] to the bare [set lhs rhs] (bare, not [Fur.set], for the same [-open Fur]
   reason as [bang_get]). Type-SAFE like [!]: [set] wants a [signal], so [:=] on a real [ref] becomes
   [set (r : _ ref) v] — a compile error, never a silent wrong write. [.mlx] uses signals, not refs
   (see fur.mli), so this is total there; plain [.ml] is untouched (the mapper gates on [!in_mlx]). *)
let is_colon_eq e = match e.pexp_desc with
  | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident ":="; _ }; _ }, [ (Nolabel, _); (Nolabel, _) ]) -> true
  | _ -> false
let colon_eq_set ~loc e = match e.pexp_desc with
  | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident ":="; _ }; _ }, [ (Nolabel, lhs); (Nolabel, rhs) ]) ->
    [%expr set [%e lhs] [%e rhs]]
  | _ -> e

let mapper = object
  inherit Ast_traverse.map as super
  method! expression e =
    let e = super#expression e in
    let e =
      if List.exists (fun a -> a.attr_name.txt = "JSX") e.pexp_attributes
      then expand ~loc:e.pexp_loc e else e
    in
    if not !in_mlx then e
    else if is_bang_get e then bang_get ~loc:e.pexp_loc e
    else if is_colon_eq e then colon_eq_set ~loc:e.pexp_loc e
    else e
end

(* ---- the parts for the server in a file that the browser has too ----
   web/ is compiled twice. What stands for the server in a file is named here, by where it stands:

     Data.local       NAME ~fallback FB FETCHER                  the fetcher of a component's data
     Data.model_local CODEC NAME ~fallback FB FETCHER
     Pulse.method_    NAME ~args ~result [~stub] ~server:HANDLER the handler of a method

   {!Browser_copy} then leaves it out of the browser's copy, and with it everything that only it uses. A [Data.local] becomes
   the [Data.local_client] that reads the seed and asks the page again: no client growth over a resource whose fetcher
   stands elsewhere. A handler's [load] is marked where handlers are lowered. *)
let data_client = ref false
let () = Driver.add_arg "-data-client" (Stdlib.Arg.Set data_client)
    ~doc:"make the browser's copy of a file of web/: without its parts for the server and what only they use"

(* the client's twin of a [local]/[model_local], and how many plain arguments stand before the fetcher *)
let client_twin (id : Longident.t) : (Longident.t * int) option =
  let twin rename = function
    | "local" -> Some (rename "local_client", 1)
    | "model_local" -> Some (rename "model_local_client", 2)
    | _ -> None
  in
  match id with
  | Lident name -> twin (fun name -> Lident name) name
  | Ldot (path, name) -> twin (fun name -> Ldot (path, name)) name
  | Lapply _ -> None

let is_of_data : Longident.t -> bool = function Ldot ((Lident "Data" | Ldot (_, "Data")), _) -> true | _ -> false

(* What is called in the end and all that it is given, also by [f @@ x], [x |> f] and [(f x) y]. *)
let rec call e =
  match e.pexp_desc with
  | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "@@"; _ }; _ }, [ (Nolabel, f); last ])
  | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "|>"; _ }; _ }, [ last; (Nolabel, f) ]) ->
      let f, args = call f in
      (f, args @ [ last ])
  | Pexp_apply (f, args) ->
      let f, first = call f in
      (f, first @ args)
  | Pexp_constraint (e, _) -> call e
  | _ -> (e, [])

(* [Server_only.fn …], however it is written *)
let is_fetcher e =
  match call e with
  | { pexp_desc = Pexp_ident { txt = Ldot ((Lident "Server_only" | Ldot (_, "Server_only")), "fn"); _ }; _ }, _ -> true
  | _ -> false

let is_method_call e =
  match call e with { pexp_desc = Pexp_ident { txt = Lident "method_" | Ldot (_, "method_"); _ }; _ }, _ :: _ -> true | _ -> false

let mark_parts_for_the_server = object
  inherit Ast_traverse.map as super
  method! expression e =
    let f, args = call e in
    super#expression
      (match f.pexp_desc with
      | _ when is_method_call e ->
          let mark = function
            | ((Labelled "server" | Optional "server") as label), handler when not (Names.is_servers handler) -> (label, Names.servers handler)
            | arg -> arg
          in
          { e with pexp_desc = Pexp_apply (f, List.map mark args) }
      | Pexp_ident ({ txt; _ } as id) -> (
          match client_twin txt with
          | None -> e
          | Some (twin, before) -> (
              let plain = List.filter_map (fun (label, arg) -> if label = Nolabel then Some arg else None) args in
              let has_fallback = List.exists (fun (label, _) -> label = Labelled "fallback") args in
              match List.nth_opt plain before with
              | Some fetcher when is_fetcher fetcher || (is_of_data txt && has_fallback) ->
                  let args = List.map (fun (label, arg) -> (label, if arg == fetcher then Names.servers arg else arg)) args in
                  { e with pexp_desc = Pexp_apply ({ f with pexp_desc = Pexp_ident { id with txt = twin } }, args) }
              | _ -> e))
      | _ -> e)
end

(* What is still there after that is a way of writing it that nobody knows here, and would take the server's code along. *)
let refuse_parts_for_the_server = object (self)
  inherit Ast_traverse.iter as super
  method! longident_loc { txt; loc } =
    let rec has_it : Longident.t -> bool = function
      | Lident name -> name = "Server_only"
      | Ldot (path, name) -> name = "Server_only" || has_it path
      | Lapply _ -> false
    in
    if has_it txt then
      Location.raise_errorf ~loc
        "fennec: this would take the server's code to the browser. Write the fetcher in the call itself, as in \
         `Data.local \"weather\" ~fallback:\"…\" (Data.Server_only.fn (fun () -> …))`"
  method! expression e =
    (match e.pexp_desc with
    | Pexp_ident { txt = Lident "method_" | Ldot (_, "method_"); loc } ->
        Location.raise_errorf ~loc
          "fennec: this would take the method's handler to the browser. Write the call directly, as in \
           `Pulse.method_ \"add_note\" ~args ~result ~server:(fun caller text -> …) ()`"
    | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "method_" | Ldot (_, "method_"); _ }; _ }, args) ->
        List.iter (fun (_, arg) -> self#expression arg) args
    | _ -> super#expression e)
end

let browser_copy ~always ~others str =
  let copy = Browser_copy.make ~always ~others (mark_parts_for_the_server#structure str) in
  refuse_parts_for_the_server#structure copy;
  copy

(* ---- THE component shape: ONE function body, no manual render thunk ----

   A Fur component is, at the runtime level, a SETUP thunk that returns a RENDER thunk
   ([Fur.comp]'s argument is [unit -> (unit -> vnode)]): setup runs ONCE per mounted
   instance (create signals, subscribe, [on_mount], derive-once values), and the render
   thunk RE-RUNS whenever a signal it reads changes. Two userland shapes both lower to it,
   and a beginner never writes the [fun () ->] split:

   1. No local state — module-level [let view = <jsx>]. Folded here into
        let make () = <module-level setup let-bindings, in source order> in fun () -> view
      (the [let () = Head.title …]-style top-level bindings become the per-instance setup).

   2. Local state / props — [let make <params> () = <setup let-ins> in <trailing jsx>].
      The author writes the render as the TRAILING EXPRESSION of the body; this transform
      emits the [fun () ->] wrapper around it. Everything BEFORE the trailing expression —
      every [let … in], [let open … in], [let () = … in] side effect — is SETUP (runs once
      when [make ~… ()] is called, i.e. once per mount). Only the trailing JSX is the render
      thunk (re-runs on signal change). This is Solid/Svelte's "component body runs once,
      reactivity lives in the markup" model.

   The boundary is keyed to the component-instance CONTRACT: a component [make]'s parameter
   list ENDS IN [()] (the JSX desugar always calls [Module.make ~props () ] — see {!expand}),
   and the render is the body after that final [()]. The explicit [fun () ->] shape STILL
   compiles unchanged (it is detected as already-thunked and left alone — backward compatible;
   migration is opt-in). A [make] whose last parameter is NOT [()] (a server-only document
   shell like [let make ctx = <html>…</html>], consumed as a plain [ctx -> vnode]) is NEVER
   wrapped — it is the full-power escape hatch.

   The ONE footgun this shape introduces, and the SAME one Solid has: a setup
   [let x = get s in …] computes [x] ONCE (at mount), so it is NOT reactive — the reactive
   forms are reading the signal IN the markup ([(get s)] / [(!s)] in the JSX) or a [memo]. We
   emit a non-fatal ppx warning on exactly that pattern (a setup binding whose RHS is a bare
   tracking read [get s] / [!s]); [peek] is the deliberate snapshot and never warns. *)
let pat_name p = match p.ppat_desc with
  | Ppat_var { txt; _ } -> Some txt
  | Ppat_constraint ({ ppat_desc = Ppat_var { txt; _ }; _ }, _) -> Some txt
  | _ -> None
let item_defines name item = match item.pstr_desc with
  | Pstr_value (_, vbs) -> List.exists (fun vb -> pat_name vb.pvb_pat = Some name) vbs
  | _ -> false

(* the unit pattern [()] — the final parameter of every component [make] (the JSX desugar
   always applies [make ~props ()]). Distinguishes a component [make ~props ()] from a shell
   [make ctx]. A [(() : unit)] constraint counts too. *)
let rec is_unit_pat p = match p.ppat_desc with
  | Ppat_construct ({ txt = Lident "()"; _ }, None) -> true
  | Ppat_constraint (p, _) -> is_unit_pat p
  | _ -> false
(* already a function (a render thunk): [fun .. -> ..] or [function | ..] — in the merged
   OCaml-5.2 AST both are [Pexp_function]. *)
let is_fun_expr e = match e.pexp_desc with Pexp_function _ -> true | _ -> false
(* descend the SETUP prelude (lets / opens / local modules / sequenced side effects, and a
   type-annotated body) to the single TRAILING expression — what the component renders. *)
let rec trailing e = match e.pexp_desc with
  | Pexp_let (_, _, body) | Pexp_open (_, body) | Pexp_letmodule (_, _, body)
  | Pexp_sequence (_, body) -> trailing body
  | Pexp_constraint (inner, _) -> trailing inner
  | _ -> e

(* ---- setup-let lint: a binding computed ONCE that looks like it wants to be reactive ----
   [get s] / [!s] (the TRACKING reads) on the RHS of a setup [let] is the footgun: the value
   is snapshotted at mount and never updates. [peek s] is the explicit non-tracking read, so
   it is left alone (a deliberate snapshot). Attached as [ocaml.ppwarning] (compiler warning,
   never an error). *)
let rhs_is_tracking_read e = match e.pexp_desc with
  | Pexp_apply ({ pexp_desc = Pexp_ident { txt = (Lident "get" | Ldot (_, "get")); _ }; _ },
                [ (Nolabel, _) ]) -> true
  | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "!"; _ }; _ }, [ (Nolabel, _) ]) -> true
  | _ -> false
let lint_setup_binding vb =
  let open Ast_builder.Default in
  if rhs_is_tracking_read vb.pvb_expr then
    let loc = vb.pvb_expr.pexp_loc in
    let name = match pat_name vb.pvb_pat with Some n -> n | None -> "this binding" in
    let msg =
      Printf.sprintf
        "Fur: setup binding %S reads a signal once (at mount) — it is NOT reactive. For a value \
         that updates, read the signal in the markup ((get s) / !s) or use a memo." name
    in
    let attr = attribute ~loc ~name:{ txt = "ocaml.ppwarning"; loc }
                 ~payload:(PStr [ pstr_eval ~loc (estring ~loc msg) [] ]) in
    { vb with pvb_attributes = attr :: vb.pvb_attributes }
  else vb
(* lint every setup [let] in a prelude (descend the same constructs as {!trailing}). *)
let rec lint_prelude e =
  match e.pexp_desc with
  | Pexp_let (rf, vbs, body) ->
    { e with pexp_desc = Pexp_let (rf, List.map lint_setup_binding vbs, lint_prelude body) }
  | Pexp_open (o, body) -> { e with pexp_desc = Pexp_open (o, lint_prelude body) }
  | Pexp_letmodule (n, m, body) -> { e with pexp_desc = Pexp_letmodule (n, m, lint_prelude body) }
  | Pexp_sequence (a, body) -> { e with pexp_desc = Pexp_sequence (a, lint_prelude body) }
  | Pexp_constraint (inner, t) -> { e with pexp_desc = Pexp_constraint (lint_prelude inner, t) }
  | _ -> e

(* wrap the trailing expression of a render BODY in [fun () ->] (the render thunk), keeping the
   setup prelude as-is, and lint the setup bindings. The body is everything after the final
   [()] parameter. *)
let wrap_render_body body =
  let loc = body.pexp_loc in
  let rec rebuild e = match e.pexp_desc with
    | Pexp_let (rf, vbs, b) ->
      { e with pexp_desc = Pexp_let (rf, List.map lint_setup_binding vbs, rebuild b) }
    | Pexp_open (o, b) -> { e with pexp_desc = Pexp_open (o, rebuild b) }
    | Pexp_letmodule (n, m, b) -> { e with pexp_desc = Pexp_letmodule (n, m, rebuild b) }
    | Pexp_sequence (a, b) -> { e with pexp_desc = Pexp_sequence (a, rebuild b) }
    | Pexp_constraint (inner, t) -> { e with pexp_desc = Pexp_constraint (rebuild inner, t) }
    | _ -> [%expr fun () -> [%e e]]   (* the trailing render expression *)
  in
  rebuild body

let param_is_unit = function
  | { pparam_desc = Pparam_val (_, _, pat); _ } -> is_unit_pat pat
  | _ -> false

(* Transform B — unify a component [make]'s body to ONE function returning JSX.
   In the merged OCaml-5.2 AST a whole curried lambda is ONE [Pexp_function] with all params in
   [params] and the body separate — and crucially the parser FOLDS an explicit trailing thunk
   into the param list: [fun ~a () -> fun () -> jsx] parses as [params = a, (), ()] + [body = jsx]
   (the extra [()]), exactly like the unified [params = a, ()] + [body = jsx] but with one more
   unit param. So we wrap iff this is the component-instance shape AND not already thunked:
     - the FINAL param is [()] (the component-instance contract — the JSX desugar always calls
       [make ~props ()]); and
     - we are NOT already returning a render thunk, detected two ways:
         · the body's trailing expr (past its setup prelude) is a [fun]/[function] — the
           explicit-thunk-WITH-setup shape [make () = let .. in fun () -> jsx] (the [let] keeps
           the thunk OUT of the merged param list); OR
         · the last TWO params are BOTH [()] — the explicit-thunk-WITHOUT-setup shape
           [make ~props () = fun () -> jsx] (the parser merged the thunk's [()] in).
   When neither tripwire fires, the body IS the render (a vnode, or a [match]/[if] over vnodes) ⇒
   wrap its trailing expr as [fun () -> …], keeping the setup prelude once. A non-unit final
   param ([make ctx = <html>…]) or a [Pfunction_cases] body falls through unwrapped — a
   server-only shell / explicit escape hatch, not a component instance. *)
(* ---- live props (see {!Fur.props}) ----
   A component [make] with props becomes
     make <params> () = Fur.props ~eq (p1, …, pn) (fun __fur_props ->
                          <setup, each function in it re-reading the props on entry>;
                          fun () -> let (p1, …, pn) = Fur.get __fur_props in <render>)
   so a KEPT instance fed new props by the reconciler renders them, and the setup's handlers and
   helpers act on them — setup itself still runs once. A non-function setup value derived from a
   prop stays the mount-time snapshot (derive it in the markup, or a memo, to follow the prop).
   Rebinding is SCOPE-CORRECT: a prop name shadowed by a setup [let], a function parameter, a match
   case or a [for] index keeps its own meaning — only free references to the prop are redirected. *)
let pat_vars p =
  (object
     inherit [string list] Ast_traverse.fold as super
     method! pattern p acc =
       match p.ppat_desc with
       | Ppat_var { txt; _ } -> super#pattern p (txt :: acc)
       | Ppat_alias (_, { txt; _ }) -> super#pattern p (txt :: acc)
       | _ -> super#pattern p acc
   end)#pattern p []
let minus xs ys = List.filter (fun x -> not (List.mem x ys)) xs
let mentions names e =
  (object
     inherit [string list] Ast_traverse.fold as super
     method! expression e acc =
       match e.pexp_desc with
       | Pexp_ident { txt = Lident n; _ } when List.mem n names && not (List.mem n acc) -> n :: acc
       | _ -> super#expression e acc
   end)#expression e []
let param_vars params =
  List.concat_map (fun p -> match p.pparam_desc with Pparam_val (_, _, pat) -> pat_vars pat | Pparam_newtype _ -> []) params

(* [let (p1, _, p3) = Fur.get __fur_props in e] — the props [e] references among [active] *)
let rebind ~props active e =
  let loc = e.pexp_loc in
  let open Ast_builder.Default in
  match mentions active e with
  | [] -> e
  | used ->
    let pat =
      match props with
      | [ n ] -> pvar ~loc n
      | _ -> ppat_tuple ~loc (List.map (fun n -> if List.mem n used then pvar ~loc n else ppat_any ~loc) props)
    in
    let silence = attribute ~loc ~name:{ txt = "ocaml.warning"; loc } ~payload:(PStr [ pstr_eval ~loc (estring ~loc "-26-27") [] ]) in
    pexp_let ~loc Nonrecursive [ { (value_binding ~loc ~pat ~expr:[%expr Fur.get __fur_props]) with pvb_attributes = [ silence ] } ] e

(* every function in a setup expression re-reads the props on entry (outermost functions only: an
   inner one already sees the outer rebinding lexically) *)
let rebind_funs ~props =
  object (self)
    inherit [string list] Ast_traverse.map_with_context as super
    method! expression active e =
      if active = [] then e
      else
        match e.pexp_desc with
        | Pexp_function (params, c, body) ->
          let act = minus active (param_vars params) in
          let body =
            match body with
            | Pfunction_body b -> Pfunction_body (rebind ~props act b)
            | Pfunction_cases (cases, l, a) ->
              Pfunction_cases (List.map (fun (cs : case) -> { cs with pc_rhs = rebind ~props (minus act (pat_vars cs.pc_lhs)) cs.pc_rhs }) cases, l, a)
          in
          { e with pexp_desc = Pexp_function (params, c, body) }
        | Pexp_let (rf, vbs, body) ->
          let bound = List.concat_map (fun vb -> pat_vars vb.pvb_pat) vbs in
          let rhs = if rf = Recursive then minus active bound else active in
          { e with pexp_desc = Pexp_let (rf, List.map (fun vb -> { vb with pvb_expr = self#expression rhs vb.pvb_expr }) vbs, self#expression (minus active bound) body) }
        | Pexp_match (x, cases) -> { e with pexp_desc = Pexp_match (self#expression active x, List.map (self#case_in active) cases) }
        | Pexp_try (x, cases) -> { e with pexp_desc = Pexp_try (self#expression active x, List.map (self#case_in active) cases) }
        | Pexp_for (pat, a, b, d, body) ->
          { e with pexp_desc = Pexp_for (pat, self#expression active a, self#expression active b, d, self#expression (minus active (pat_vars pat)) body) }
        | Pexp_letop _ -> e
        | _ -> super#expression active e
    method case_in active (cs : case) =
      let act = minus active (pat_vars cs.pc_lhs) in
      { cs with pc_guard = Option.map (self#expression act) cs.pc_guard; pc_rhs = self#expression act cs.pc_rhs }
  end

(* the setup prelude → [Fur.props] form: walk the prelude (tracking the prop names its lets shadow),
   rewrite its functions, and close with the render thunk rebinding the props still in scope *)
let live_props_body ~props prelude ~render_of =
  let loc = prelude.pexp_loc in
  let open Ast_builder.Default in
  let m = rebind_funs ~props in
  let rec go active e =
    match e.pexp_desc with
    | Pexp_let (rf, vbs, b) ->
      let bound = List.concat_map (fun vb -> pat_vars vb.pvb_pat) vbs in
      let rhs = if rf = Recursive then minus active bound else active in
      let vbs = List.map (fun vb -> lint_setup_binding { vb with pvb_expr = m#expression rhs vb.pvb_expr }) vbs in
      { e with pexp_desc = Pexp_let (rf, vbs, go (minus active bound) b) }
    | Pexp_open (o, b) -> { e with pexp_desc = Pexp_open (o, go active b) }
    | Pexp_letmodule (n, me, b) -> { e with pexp_desc = Pexp_letmodule (n, me, go active b) }
    | Pexp_sequence (a, b) -> { e with pexp_desc = Pexp_sequence (m#expression active a, go active b) }
    | Pexp_constraint (inner, t) -> { e with pexp_desc = Pexp_constraint (go active inner, t) }
    | _ ->
      let r = render_of e in
      [%expr fun () -> [%e rebind ~props active r]]
  in
  let tuple = match props with [ n ] -> evar ~loc n | ns -> pexp_tuple ~loc (List.map (evar ~loc) ns) in
  let eq =
    match props with
    | [ _ ] -> [%expr fun a b -> a == b]
    | ns ->
      let a i = "__fur_a" ^ string_of_int i and b i = "__fur_b" ^ string_of_int i in
      let pa = ppat_tuple ~loc (List.mapi (fun i _ -> pvar ~loc (a i)) ns) and pb = ppat_tuple ~loc (List.mapi (fun i _ -> pvar ~loc (b i)) ns) in
      let conj = List.mapi (fun i _ -> [%expr [%e evar ~loc (a i)] == [%e evar ~loc (b i)]]) ns in
      let body = List.fold_left (fun acc c -> [%expr [%e acc] && [%e c]]) (List.hd conj) (List.tl conj) in
      [%expr fun [%p pa] [%p pb] -> [%e body]]
  in
  [%expr Fur.props ~eq:[%e eq] [%e tuple] (fun __fur_props -> [%e go props prelude])]

let dedup l = List.fold_left (fun acc x -> if List.mem x acc then acc else acc @ [ x ]) [] l

(* [make … () () = …], with one [()] too many. The tree is that of [make … () = fun () -> …], whose second [()] is the render
   thunk's; the place tells them apart, since "= fun" does not fit into three characters. Without that one the component is
   what its author means: what stands before the markup is setup, and its signals live on. *)
let without_surplus_unit params =
  match List.rev params with
  | b :: (a :: _ as rest)
    when param_is_unit a && param_is_unit b && b.pparam_loc.loc_start.pos_cnum - a.pparam_loc.loc_end.pos_cnum < 4 -> List.rev rest
  | _ -> params

let wrap_make_expr e =
  match e.pexp_desc with
  | Pexp_function (params, constr, Pfunction_body body) ->
    let params = without_surplus_unit params in
    let last_two_unit = match List.rev params with
      | a :: b :: _ -> param_is_unit a && param_is_unit b | _ -> false in
    let final_unit = match List.rev params with p :: _ -> param_is_unit p | [] -> false in
    let props = dedup (param_vars (List.filter (fun p -> not (param_is_unit p)) params)) in
    let explicit_thunk = match (trailing body).pexp_desc with
      | Pexp_function ([ p ], None, Pfunction_body _) -> param_is_unit p | _ -> false in
    if not final_unit then e
    else if props = [] then
      (if (not last_two_unit) && not (is_fun_expr (trailing body)) then
         { e with pexp_desc = Pexp_function (params, constr, Pfunction_body (wrap_render_body body)) }
       else e)
    else if last_two_unit || explicit_thunk then
      (* [make ~props () = fun () -> …] (the parser merged the thunk's [()]) is all render: there is no setup. And
         [make ~props () = <setup> in fun () -> …] *)
      let loc = body.pexp_loc in
      let params, body = if last_two_unit then (List.rev (List.tl (List.rev params)), [%expr fun () -> [%e body]]) else (params, body) in
      let render_of r = match r.pexp_desc with Pexp_function (_, _, Pfunction_body r) -> r | _ -> r in
      { e with pexp_desc = Pexp_function (params, constr, Pfunction_body (live_props_body ~props body ~render_of)) }
    else if is_fun_expr (trailing body) then e
    else { e with pexp_desc = Pexp_function (params, constr, Pfunction_body (live_props_body ~props body ~render_of:Fun.id)) }
  | _ -> e
let wrap_make_binding vb =
  if pat_name vb.pvb_pat = Some "make"
  then { vb with pvb_expr = wrap_make_expr vb.pvb_expr }
  else vb

let rec componentize str =
  let open Ast_builder.Default in
  (* recurse into nested module structures first (so generated route files, which
     hold one page per nested module, get each page's `view` turned into `make`) *)
  let str = List.map (fun item -> match item.pstr_desc with
    | Pstr_module ({ pmb_expr = { pmod_desc = Pmod_structure s; _ } as me; _ } as mb) ->
      { item with pstr_desc =
          Pstr_module { mb with pmb_expr = { me with pmod_desc = Pmod_structure (componentize s) } } }
    | _ -> item) str in
  if List.exists (item_defines "make") str then
    (* Transform B: a component [make] is unified (trailing-JSX → render thunk) but otherwise
       kept verbatim — the escape hatch. Non-[make] bindings are untouched. Gated to [.mlx]
       component files: the fur.ppx is ALSO attached to plain [.ml] libs (fennec.fur core,
       sift, …) for inline tests, and THOSE define ordinary [make]s ([Router.make], …) that
       return records/values, not render thunks — those must never be wrapped. ([.mlx] is the
       same reliable gate the [!s] read sugar uses; the generated route files are [.mlx].) *)
    if !in_mlx then
      List.map (fun item -> match item.pstr_desc with
        | Pstr_value (rf, vbs) -> { item with pstr_desc = Pstr_value (rf, List.map wrap_make_binding vbs) }
        | _ -> item) str
    else str
  (* gated to [.mlx] like Transform B: the fur.ppx also preprocesses plain [.ml] libs (fennec.fur core
     itself), where a module that merely has a [view] value must keep every binding above it *)
  else if (not !in_mlx) || not (List.exists (item_defines "view") str) then str
  else begin
    (* Transform A: no [make], a [view] — fold the module-level setup [let]s that PRECEDE [view] into
       [make]'s body (run once per mount) and emit [make] AT [view]'s position. Every OTHER item —
       [%%style], nested modules, types, and trailing inline [let%test]s — passes through unchanged in
       source order. Emitting [make] in place (not appended last) is what lets a [let%test] written
       BELOW the component reference the generated [make] (forward references don't resolve). *)
    let setup = ref [] and emitted = ref false in
    List.concat_map (fun item -> match item.pstr_desc with
      | Pstr_value (_, vbs) when List.exists (fun vb -> pat_name vb.pvb_pat = Some "view") vbs ->
        (match List.find_opt (fun vb -> pat_name vb.pvb_pat = Some "view") vbs with
         | Some vb ->
           let loc = vb.pvb_expr.pexp_loc in
           let render = [%expr fun () -> [%e vb.pvb_expr]] in
           (* lint the setup bindings ([let x = get s] above [view] is the same once-only footgun),
              then fold them in source order in front of the render thunk. *)
           let body = List.fold_left
               (fun body (rf, vbs) -> pexp_let ~loc rf (List.map lint_setup_binding vbs) body)
               render !setup in
           emitted := true;
           [ [%stri let make () = [%e body]] ]
         | None -> [ item ])
      | Pstr_value (rf, vbs) when not !emitted -> setup := (rf, vbs) :: !setup; []
      | _ -> [ item ])
      str
  end

(* <template>…</template> block: a top-level JSX <template> expression. Rewrite it to
   `let view = <its children>` (single child as-is, multiple wrapped in a fragment),
   BEFORE the JSX mapper runs — then componentize folds it into `make` as usual. *)
let is_jsx e = List.exists (fun a -> a.attr_name.txt = "JSX") e.pexp_attributes
let desugar_blocks str =
  List.map (fun item -> match item.pstr_desc with
    | Pstr_eval (e, _) when is_jsx e ->
      (match e.pexp_desc with
       | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "template"; _ }; _ }, args) ->
         let loc = e.pexp_loc in
         let children = List.fold_left (fun acc (l, a) -> match l with
           | Labelled "children" | Optional "children" -> Some a | _ -> acc) None args in
         let view = (match children with
           | None -> [%expr Fur.frag []]
           | Some c -> (match list_elements c with
               | Some [ single ] -> single        (* one root *)
               | _ -> [%expr Fur.frag [%e c]]))    (* many roots -> fragment *)
         in
         [%stri let view = [%e view]]
       | _ -> item)
    | _ -> item) str

(* Auto-bind route params from the FILENAME. A file whose path has segments marked
   `name_` (param) or `name__` (catch-all) — e.g. products/id_.mlx — gets a typed
   `let <name> = Fur.param_or "<key>" ""` injected, folded by componentize into the
   per-instance setup (so it reads the live route param each render). The binding is a
   plain `string`; carry a warning-suppression attr so an unused param never errors.
   Only injected when the file will be componentized (has `view`, no explicit `make`)
   so the binding always lands in setup, never at module-init. *)
let route_params fname =
  String.split_on_char '/' (try Filename.chop_extension fname with _ -> fname)
  |> List.filter_map (fun c ->
       let n = String.length c in
       if n >= 3 && c.[n-1] = '_' && c.[n-2] = '_' then Some (String.sub c 0 (n-2), "*")
       else if n >= 2 && c.[n-1] = '_' && c.[n-2] <> '_' then Some (String.sub c 0 (n-1), String.sub c 0 (n-1))
       else None)
let input_fname str =
  List.fold_left (fun acc item ->
    match acc with Some _ -> acc | None ->
      let p = item.pstr_loc.loc_start.Lexing.pos_fname in
      if p = "" || p = "_none_" then None else Some p) None str
  |> Option.value ~default:""
let inject_params str =
  let open Ast_builder.Default in
  if (not (List.exists (item_defines "view") str)) || List.exists (item_defines "make") str then str
  else
    match route_params (input_fname str) with
    | [] -> str
    | params ->
      let loc = Location.none in
      let no_unused = attribute ~loc ~name:{ txt = "warning"; loc }
                        ~payload:(PStr [ pstr_eval ~loc (estring ~loc "-26-27") [] ]) in
      let bindings = List.map (fun (name, key) ->
        let vb = { (value_binding ~loc ~pat:(ppat_var ~loc { txt = name; loc })
                      ~expr:[%expr Fur.param_or [%e estring ~loc key] ""])
                   with pvb_attributes = [ no_unused ] } in
        pstr_value ~loc Nonrecursive [ vb ]) params in
      bindings @ str

(* ---- handler files (web/handlers/<name>.mlx) ----
   A HANDLER is ONE .mlx: an isomorphic `view : payload -> vnode` + a server `load : conn -> outcome`,
   over a `payload` type (which derives its `codec`). The fur ppx (-handler) derives key/bundle from
   the FILENAME and fuses them, so the file holds zero plumbing:
     - server (-handler):              wrap `load` with the facade opened (so Conn/render/redirect
                                       resolve) and append `serve` (run load -> seed+SSR via render_doc,
                                       or redirect/error/not_found);
     - client (-handler -conn-client): STRIP `load`, append `boot` (start_page over the seeded view),
                                       so the jsoo bundle never sees Conn.
   The ONLY Conn-aware code is the generated server `serve`. This is Eliom's server/client section
   split via one driver flag — no second source file, no userland ceremony. *)
let handler_mode = ref false
let () = Driver.add_arg "-handler" (Stdlib.Arg.Set handler_mode)
    ~doc:"compile a web/handlers/*.mlx file (payload/load/view -> serve+boot)"
let conn_client = ref false
let () = Driver.add_arg "-conn-client" (Stdlib.Arg.Set conn_client)
    ~doc:"strip the server `load` (the client/jsoo build of a handler)"

(* the app's chrome for every form handler of a library, declared ONCE on its ppx line
   ([-handler-template Default.make -handler-styles Pb_styles.css]) instead of two lines per file; a
   handler that declares its own [let template] / [let styles] still wins *)
let handler_template = ref ""
let handler_styles = ref ""
let () =
  Driver.add_arg "-handler-template" (Stdlib.Arg.Set_string handler_template)
    ~doc:"PATH the document shell every form handler renders in (unless it declares [let template])";
  Driver.add_arg "-handler-styles" (Stdlib.Arg.Set_string handler_styles)
    ~doc:"PATH the scoped CSS every form handler inlines (unless it declares [let styles])"

let handler_name str =
  let f = input_fname str in
  let base = (try Filename.basename f with _ -> f) in
  (try Filename.chop_extension base with _ -> base)

let desugar_handler str =
  let open Ast_builder.Default in
  let loc = Location.none in
  let name = handler_name str in
  let key = estring ~loc ("handler:" ^ name) in
  let bundle = estring ~loc ("/_handlers/" ^ name ^ "/main.js") in
  (* the server gets [load] with its opens; in the browser's copy it is marked as the server's, and {!Browser_copy} leaves it
     out, with everything that only it uses *)
  let of_load e =
    if !conn_client then Names.servers e
    else
      (* open Fennec (Accounts/Pulse/Sift…) + the Paw HTTP carrier as MODULES (so [Conn]/[Http]/[Cookie]
         resolve bare) + Handler LAST (so [render]/[html]/[json]/[redirect] are its outcome verbs). We
         bind Conn/Http/Cookie as modules rather than [open Paw] on purpose: opening Paw would bring its
         [type t] (= the paw fn type) into scope and shadow the payload [type t] a [load]/[view] annotates
         ([let p : t = …]). The opens stay LOCAL to [load] (never reach the client build). *)
      [%expr
        let open Fennec in
        let module Conn = Paw.Conn in
        let module Http = Paw.Http in
        let module Cookie = Paw.Cookie in
        let open Fennec_fur_handler.Handler in
        [%e e]]
  in
  let body =
    List.map
      (fun item ->
        match item.pstr_desc with
        | Pstr_value (rf, vbs) ->
            let of_binding vb = if pat_name vb.pvb_pat = Some "load" then { vb with pvb_expr = of_load vb.pvb_expr } else vb in
            { item with pstr_desc = Pstr_value (rf, List.map of_binding vbs) }
        | _ -> item)
      str
  in
  let extra =
    if !conn_client then
      [ [%stri let boot () =
          Fur_csr.start_page (fun () -> view (Fennec_fur_handler.Handler.payload codec ~key:[%e key])) ] ]
    else
      [ [%stri let serve conn =
          Fennec.Fur.Data.with_context @@ fun () ->   (* per-request seed + Head isolation for this render *)
          Paw.Conn.with_current conn @@ fun () ->   (* the components' fetchers ask whose request it is *)
          match load conn with
          | Fennec_fur_handler.Handler.Render p ->
              Fennec.Fur.Handler.respond conn
                (Fennec_fur_handler.Handler.render_doc ~key:[%e key] ~codec ~bundle:[%e bundle] p view)
          | Fennec_fur_handler.Handler.Html p ->
              Fennec.Fur.Handler.respond conn (Fennec_fur_handler.Handler.render_static (view p))
          | Fennec_fur_handler.Handler.Json s -> Paw.Conn.json conn s
          | Fennec_fur_handler.Handler.Text s -> Paw.Conn.text conn s
          | Fennec_fur_handler.Handler.Redirect u -> Paw.Conn.redirect conn u
          | Fennec_fur_handler.Handler.Not_found -> Paw.Conn.text ~status:404 conn "Not found"
          | Fennec_fur_handler.Handler.Error s -> Paw.Conn.text ~status:s conn ("Error " ^ string_of_int s) ] ]
  in
  body @ extra

(* FORM handler (server-rendered, no bundle): payload `type t` + `view : Form.ctx -> vnode` +
   `submit : conn -> t -> Form.outcome`. We generate get/post/serve. Re-rendering HTML is first-class:
   the author returns `again`/`redirect`/`page`, and codec-invalid input auto re-renders the form with
   the per-field errors AND the submitted values preserved (Form.ctx carries the conn). The client build
   (-conn-client) strips it to `type t` (no Form/Handler/Conn client-side; route-gen never bundles it). *)
let desugar_form_handler str =
  let loc = Location.none in
  if !conn_client then
    (* a form handler has no client half — keep only the payload type (codec-only, dead), drop the rest *)
    List.filter (fun item -> match item.pstr_desc with Pstr_type _ -> true | _ -> false) str
  else
    let body =
      List.concat_map
        (fun item ->
          match item.pstr_desc with
          | Pstr_value (rf, [ vb ]) when pat_name vb.pvb_pat = Some "submit" ->
            (* open the facade LOCALLY in `submit` so it reads `again …`/`redirect …`/`page …` bare and
               can use Pulse/Conn for real work — never leaking into the client (load-less, stripped).
               Conn/Http/Cookie come in as MODULES (not [open Paw]) so Paw's [type t] never shadows the
               form payload [type t] that `submit (t : t)` annotates; Form is opened last for its verbs. *)
            let e = [%expr
              let open Fennec in
              let module Conn = Paw.Conn in
              let module Http = Paw.Http in
              let module Cookie = Paw.Cookie in
              let open Fennec.Fur.Form in
              [%e vb.pvb_expr]] in
            [ { item with pstr_desc = Pstr_value (rf, [ { vb with pvb_expr = e } ]) } ]
          | _ -> [ item ])
        str
    in
    (* A form handler may declare [let template = Some_shell.make] and/or [let styles = App_styles.css]
       to render inside the app's OWN document shell (theme + chrome, no bundle) — the same [let template]
       the app's main.mlx uses — instead of the framework's bare [default_template]. We thread whichever it
       declares into every generated Handler.html call; declare neither and it stays the minimal static
       shell as before. So a handler matches the site with no [Head.link] boilerplate in the view. *)
    let declares name =
      List.exists (fun item -> match item.pstr_desc with
        | Pstr_value (_, vbs) -> List.exists (fun vb -> pat_name vb.pvb_pat = Some name) vbs
        | _ -> false) str
    in
    let open Ast_builder.Default in
    let ident path = pexp_ident ~loc { txt = Longident.parse path; loc } in
    let slot name default =
      if declares name then [ (Labelled name, pexp_ident ~loc { txt = Lident name; loc }) ]
      else if default <> "" then [ (Labelled name, ident default) ]
      else []
    in
    let chrome = slot "styles" !handler_styles @ slot "template" !handler_template in
    let html ?(status = []) conn_e view_e =
      pexp_apply ~loc [%expr Fennec.Fur.Handler.html] (status @ chrome @ [ (Nolabel, conn_e); (Nolabel, view_e) ])
    in
    let extra =
      [ [%stri
          let get conn =
            (* the same flash every page reads ([Fur.flash]): taken out of the session as this page renders *)
            let flash = Fur.flash () in
            [%e html [%expr conn] [%expr view (Fennec.Fur.Form.ctx ~conn ~flash ?alert:(Fur.alert ()) ~errors:[] ())]]];
        [%stri
          let post conn =
            let rerender errs = [%e pexp_apply ~loc [%expr Fennec.Fur.Form.again_html] (chrome @ [ (Nolabel, [%expr conn]); (Nolabel, [%expr errs]); (Nolabel, [%expr view]) ])] in
            match Fennec.Fur.Form.read codec conn with
            | Error errs -> rerender errs
            | Ok t -> (
              match Fennec.Fur.Form.submitting (fun () -> submit conn t) with
              | Fennec.Fur.Form.Again errs -> rerender errs
              | Fennec.Fur.Form.Redirect { url; flash; alert } -> Fennec.Fur.Handler.redirect conn url ?flash ?alert
              | Fennec.Fur.Form.Page v -> [%e html [%expr conn] [%expr v]])];
        [%stri
          let serve conn =
            (* per-request seed + Head isolation, and the request's URL as the view's ambient router *)
            Fennec.Fur.Handler.scope conn @@ fun () ->
            (* a record that isn't there (or isn't there for this caller) — raised by the view or by the
               workflow a submit calls — is a 404 in the handler's own chrome, never a 500 *)
            try match Paw.Conn.meth conn with Paw.Http.POST -> post conn | _ -> get conn
            with Fennec.Fur.Handler.Missing ->
              [%e html ~status:[ (Labelled "status", [%expr 404]) ] [%expr conn]
                    (if declares "missing" then [%expr missing ()] else [%expr Fennec.Fur.Handler.missing_view ()])]] ]
    in
    (* alias Form so the view's `Form.ctx`/`Form.flash`/`Form.error`/… resolve: the handler lib opens
       CORE Fur (which has no Form — the client mirror needs core Fur, as Fennec.Fur.Form is native-only).
       Dropped in the client build (the strip above keeps only `type t`). *)
    [%stri module Form = Fennec.Fur.Form] :: (body @ extra)

(* ---- method files (web/methods/<name>.mlx) — the RPC transport, "slots in a module" ----
   A METHOD is ONE .mlx whose filename-named function IS the server authority. The fur ppx (-method)
   reads its annotated signature, DERIVES the wire contract (arg/result Sift codecs), and lowers the
   whole thing to an [Pulse.method_] call:
     - server (-method):              register the body as the handler (contract from the types);
     - client (-method -data-client): the call without the handler. {!Browser_copy} leaves out the body (its
                                       workflows, C deps, secrets) and what only it uses; the call and the
                                       optimistic guess stay, so that a component can call it.
   The pure-server method is just a typed function; nothing else is required. A hand-written [Pulse.method_]
   call stays available beside the sugar. Any other way to write it is an error: what is not known to be a
   method would go to the browser with its body. *)
let method_mode = ref false
let () = Driver.add_arg "-method" (Stdlib.Arg.Set method_mode)
    ~doc:"compile a web/methods/*.mlx file (a typed fn -> Pulse.method_ with a derived contract)"

(* core_type -> the Sift codec for the wire contract. Unlike Sift's [base_codec] (which strips list/option
   for field-key purposes) this PRESERVES them, since here the type IS the wire shape. *)
let rec method_codec_of_type ~loc (ct : core_type) : expression =
  let open Ast_builder.Default in
  match ct.ptyp_desc with
  | Ptyp_constr ({ txt = Lident "string"; _ }, []) -> [%expr Sift.string]
  | Ptyp_constr ({ txt = Lident "int"; _ }, []) -> [%expr Sift.int]
  | Ptyp_constr ({ txt = Lident "float"; _ }, []) -> [%expr Sift.float]
  | Ptyp_constr ({ txt = Lident "bool"; _ }, []) -> [%expr Sift.bool]
  | Ptyp_constr ({ txt = Lident "unit"; _ }, []) -> [%expr Sift.unit]
  | Ptyp_constr ({ txt = Lident "list"; _ }, [ el ]) -> [%expr Sift.list [%e method_codec_of_type ~loc el]]
  | Ptyp_constr ({ txt = Lident "option"; _ }, [ el ]) -> [%expr Sift.option [%e method_codec_of_type ~loc el]]
  | Ptyp_constr ({ txt = Lident "t"; _ }, []) -> [%expr codec]
  | Ptyp_constr ({ txt = Ldot (m, "t"); _ }, []) -> pexp_ident ~loc { txt = Ldot (m, "codec"); loc }
  | _ ->
      Location.raise_errorf ~loc
        "fennec: a method argument/result must be serializable — a primitive (string/int/float/bool/unit), \
         a list/option of one, or a [@@deriving model] type written M.t; this type isn't"

let method_args_ctor ~loc (codecs : expression list) : expression =
  match codecs with
  | [] -> [%expr Sift.a0]
  | [ c ] -> [%expr Sift.a1 [%e c]]
  | [ c1; c2 ] -> [%expr Sift.a2 [%e c1] [%e c2]]
  | [ c1; c2; c3 ] -> [%expr Sift.a3 [%e c1] [%e c2] [%e c3]]
  | _ ->
      Location.raise_errorf ~loc
        "fennec: a method takes at most 3 arguments; group extra ones into a [@@deriving model] record"

(** [let%optimistic add_task title = Task.create { Task.id = ""; title; body = "" }] is a method's
    optimistic update (latency compensation, Meteor's client stub / method
    simulation): the browser applies this guess to its reactive store instantly, before the server
    answers — the UI updates without waiting, and rolls back if the server rejects the call. Written next
    to the method in web/methods/<name>.mlx; never runs on the server. It only predicts a call's effect: to
    call a method from the client, use {!Pulse.call} instead. *)

(** [let%authorize echo message = if Pulse.user_id () = None then Pulse.forbidden ()] is a method's
    authorization guard: restrict who may call a method — only signed-in users, admins, the owner. It
    runs on the server before the handler, with the method's own arguments, and denies the call by
    raising [Pulse.forbidden]; the caller is ambient: [Pulse.user_id ()]. *)

(** [let[@limit 10, 1.] send_message … = …] rate-limits a method per caller: a burst of 10, then one a
    second (Meteor's DDPRateLimiter rule, in one attribute). Server-side, charged before the
    [let%authorize] guard and the body; an empty bucket denies the call ([Pulse.limit]). *)
let method_limit ~name (vb : value_binding) : expression option =
  List.find_map
    (fun a ->
      if a.attr_name.txt <> "limit" then None
      else
        let loc = a.attr_loc in
        match a.attr_payload with
        | PStr [ { pstr_desc = Pstr_eval ([%expr 0, [%e? _]], _); _ } ] ->
            Location.raise_errorf ~loc "fennec: a limit of 0 at once would let nobody call this method. Without [@limit] everybody may, as often as they like"
        | PStr [ { pstr_desc = Pstr_eval ([%expr [%e? burst], [%e? per_second]], _); _ } ] ->
            Some
              [%expr
                Pulse.limit ~name:[%e Ast_builder.Default.estring ~loc name] ~burst:[%e burst]
                  ~per_second:[%e per_second] ()]
        | _ ->
            Location.raise_errorf ~loc
              "fennec: write a method's rate limit as [@limit burst, per_second] — e.g. [@limit 10, 1.] (10 at once, then one a second, per caller)")
    vb.pvb_attributes

let desugar_method str =
  let open Ast_builder.Default in
  let name = handler_name str in
  let refuse loc format = Location.raise_errorf ~loc ("fennec: " ^^ format) in
  (* pass 1: pull out the optional slots, dropping their items.
     - [let%optimistic … = …] — the client's latency-compensation guess. A SEPARATE function from the
       (server-only, stripped) handler, so it can differ intelligently AND no server code can leak into
       it (the handler is removed from the client build wholesale; the slot is the only thing that runs
       there). Spliced into ?stub below.
     - [let%authorize f args… = …] — a guard run before the handler, SERVER-SIDE (authoritative; auth is
       never the client's call). It takes the SAME params as the method and gates on the AMBIENT caller
       ([Pulse.user_id ()], Meteor's [this.userId] — no [inv] parameter); it raises to deny ([Pulse.forbidden]).
       The optimistic guess stays ungated and simply rolls back if the server denies — so an unauthorized
       action's optimistic row reverts, like any rejected method. *)
  let slot_of item =
    match item.pstr_desc with
    | Pstr_extension (({ txt = ("optimistic" | "authorize") as slot; loc }, payload), _) -> (
        match payload with
        | PStr [ { pstr_desc = Pstr_value (_, [ vb ]); _ } ] when pat_name vb.pvb_pat = Some name -> Some (slot, vb)
        | _ -> refuse loc "a let%%%s goes with the method of its file, under the same name: `let%%%s %s … = …`" slot slot name)
    | _ -> None
  in
  let slots = List.filter_map slot_of str in
  (* A slot may use what stands above it, also below the method. So the method takes the place of the last slot. *)
  let str =
    let before, own, after =
      List.fold_left
        (fun (before, own, after) item ->
          if Option.is_some (slot_of item) then (after @ before, own, [])
          else if own <> [] then (before, own, item :: after)
          else if item_defines name item then (before, [ item ], after)
          else (item :: before, own, after))
        ([], [], []) str
    in
    List.rev before @ own @ List.rev after
  in
  let slot wanted =
    match List.filter (fun (slot, _) -> slot = wanted) slots with
    | [] -> None
    | [ (_, vb) ] -> Some vb.pvb_expr
    | _ :: (_, again) :: _ -> refuse again.pvb_pat.ppat_loc "a method has one let%%%s, and this is another" wanted
  in
  let optimistic = slot "optimistic" and authorize = slot "authorize" in
  let as_in = Printf.sprintf "as in `let %s (text : string) : unit = …`" name in
  (match (List.filter (item_defines name) str, str) with
  | [ { pstr_desc = Pstr_value (Nonrecursive, [ _ ]); _ } ], _ | [], [] -> ()
  | [ { pstr_loc; _ } ], _ ->
      refuse pstr_loc "a method stands by itself, without `rec` and `and`, %s. What it needs beside it is a helper of its own" as_in
  | _ :: { pstr_loc; _ } :: _, _ -> refuse pstr_loc "a file has one method, and this is a second `%s`" name
  | [], first :: _ ->
      refuse first.pstr_loc
        "a file of web/methods/ has the method of its name, %s. A helper that only the server uses can stand beside it, or in a \
         plain .ml of this folder"
        as_in);
  (* pass 2: lower the filename-named function (the server handler) into the Pulse.method_ seam, deriving
     the contract from its signature. *)
  List.map
    (fun item ->
      match item.pstr_desc with
      | Pstr_value (rf, [ vb ]) when pat_name vb.pvb_pat = Some name -> (
        match vb.pvb_expr.pexp_desc with
        | Pexp_function (params, Some (Pconstraint ret_ty), Pfunction_body body) ->
            let loc = vb.pvb_loc in
            (* each parameter must be type-annotated — the wire contract is read off the signature *)
            let parts =
              List.map
                (fun p ->
                  match p.pparam_desc with
                  | Pparam_val (_lbl, _def, pat) -> (
                    match pat.ppat_desc with
                    | Ppat_constraint (inner, ty) -> (ty, inner)
                    | _ ->
                        Location.raise_errorf ~loc:pat.ppat_loc
                          "fennec: annotate this method parameter's type — the wire contract is derived \
                           from the signature")
                  | Pparam_newtype _ ->
                      Location.raise_errorf ~loc:p.pparam_loc "fennec: a method parameter must be a value")
                params
            in
            let args_e = method_args_ctor ~loc (List.map (fun (ty, _) -> method_codec_of_type ~loc ty) parts) in
            let result_e = method_codec_of_type ~loc ret_ty in
            (* the handler receives the args by the SAME patterns the author wrote (a tuple if >1) *)
            let argpat = match List.map snd parts with [ p ] -> p | ps -> ppat_tuple ~loc ps in
            (* a [let%authorize] guard runs first, server-side, applied to the same args (deny = raise) *)
            let server_body =
              match authorize with
              | None -> body
              | Some guard ->
                  let arg_vars =
                    List.map
                      (fun (_ty, pat) ->
                        match pat.ppat_desc with
                        | Ppat_var { txt; loc } -> evar ~loc txt
                        | _ ->
                            Location.raise_errorf ~loc:pat.ppat_loc
                              "fennec: a method using let%%authorize needs plain-name parameters (the guard \
                               is applied to them)")
                      parts
                  in
                  let guard_app = pexp_apply ~loc guard (List.map (fun e -> (Nolabel, e)) arg_vars) in
                  [%expr
                    [%e guard_app];
                    [%e body]]
            in
            let server_body =
              match method_limit ~name vb with
              | None -> server_body
              | Some charge ->
                  [%expr
                    [%e charge];
                    [%e server_body]]
            in
            (* the handler + its [let%authorize] guard take ONLY the method's params — the caller is ambient
               (Pulse.user_id (), Meteor's [this.userId]), bound around the handler by the server facade. *)
            let server_fn = [%expr fun _inv [%p argpat] -> [%e server_body]] in
            (* the optimistic stub: run the slot's body under [Coll_writer.with_sim] so its model verbs
               predict the local cache. The slot fn is applied to fresh arg vars matching the contract's
               arity, and its result is [ignore]d HERE — so the slot body stays a straight expression,
               no [ignore] in userland. *)
            let stub_opt =
              Option.map
                (fun slot_fn ->
                  let argvars = List.mapi (fun i _ -> Printf.sprintf "__a%d" i) parts in
                  let stub_argpat =
                    match argvars with [ v ] -> pvar ~loc v | vs -> ppat_tuple ~loc (List.map (pvar ~loc) vs)
                  in
                  let applied = pexp_apply ~loc slot_fn (List.map (fun v -> (Nolabel, evar ~loc v)) argvars) in
                  [%expr fun __w [%p stub_argpat] -> Coll_writer.with_sim __w (fun () -> ignore [%e applied])])
                optimistic
            in
            let call =
              match stub_opt with
              | None ->
                  [%expr
                    Pulse.method_ [%e estring ~loc name] ~args:[%e args_e] ~result:[%e result_e]
                      ~server:[%e server_fn] ()]
              | Some stub ->
                  [%expr
                    Pulse.method_ [%e estring ~loc name] ~args:[%e args_e] ~result:[%e result_e]
                      ~stub:[%e stub] ~server:[%e server_fn] ()]
            in
            let pvb_attributes = List.filter (fun a -> a.attr_name.txt <> "limit") vb.pvb_attributes in
            { item with pstr_desc = Pstr_value (rf, [ { vb with pvb_expr = call; pvb_attributes } ]) }
        | Pexp_function _ ->
            refuse vb.pvb_pat.ppat_loc "annotate what this method returns — the wire contract is derived from the signature, %s" as_in
        | _ when not (is_method_call vb.pvb_expr) ->
            (* whatever it is, nobody could say which part of it is the server's *)
            refuse vb.pvb_expr.pexp_loc "a method is written as a function, %s, or as a call of `Pulse.method_`" as_in
        | _ -> (
            match (slots, List.find_opt (fun a -> a.attr_name.txt = "limit") vb.pvb_attributes) with
            | (slot, _) :: _, _ ->
                refuse vb.pvb_expr.pexp_loc
                  "a let%%%s goes with a method that is written as a function. Beside `Pulse.method_` nothing would run it: put it \
                   into ~%s"
                  slot
                  (if slot = "optimistic" then "stub" else "server")
            | [], Some { attr_loc; _ } ->
                refuse attr_loc
                  "[@limit] goes with a method that is written as a function. Beside `Pulse.method_` nothing would charge it: call \
                   `Pulse.limit` in its ~server"
            | [], None -> item))
      | _ -> item)
    str

(** [[%%style {scss| .card { padding: 1rem } |scss}]] is a component's colocated, scoped CSS: written in
    the component file it styles (SCSS nesting allowed), its class names scoped to that component so styles
    never leak, bundled into the app's stylesheet. *)

let scan_scope str = List.iter (fun item -> match item.pstr_desc with
  | Pstr_extension (({ txt = "style"; _ },
      PStr [ { pstr_desc = Pstr_eval ({ pexp_desc = Pexp_constant (Pconst_string (css,_,_)); _ }, _); _ } ]), _) ->
    module_scope := Some (scope_of css)
  | _ -> ()) str
(* An app's document shell is rendered by the server alone. The app's mount, which both sides have, names it, so the browser
   gets an empty one: neither the shell nor what it reads goes along. *)
let without_the_shell str =
  let is_apps_main file = Filename.basename file = "main.mlx" && Filename.(basename (dirname (dirname file))) = "apps" in
  if not (is_apps_main (input_fname str)) then str
  else
    let of_binding vb =
      let loc = vb.pvb_loc in
      if pat_name vb.pvb_pat <> Some "template" then vb
      else { vb with pvb_expr = [%expr let _ = [%e Names.servers vb.pvb_expr] in fun _ -> Fur.raw ""] }
    in
    List.map
      (fun item ->
        match item.pstr_desc with
        | Pstr_value (rf, vbs) -> { item with pstr_desc = Pstr_value (rf, List.map of_binding vbs) }
        | _ -> item)
      str

let impl str =
  module_scope := None;
  (* per-file gate for the [!s] read sugar (see [in_mlx]): the original source path is preserved in
     locations even after mlx-pp, so a [.mlx] extension reliably distinguishes a Fur component file
     (signals; [!s] = read) from a plain [.ml] in the same lib (refs; [!] = deref). *)
  (* a method file is server OCaml (+ later an optimistic slot using the explicit signal API), never JSX
     with signals, so [!] stays OCaml deref there even though the file is .mlx *)
  in_mlx := (let f = input_fname str in Filename.check_suffix f ".mlx") && not !method_mode;
  scan_scope str;
  let str = List.filter (fun item -> match item.pstr_desc with
    | Pstr_extension (({ txt = "style"; _ }, _), _) -> false | _ -> true) str in
  (* MLX desugaring first (turn JSX into plain OCaml), THEN append executable doc-block tests. Handler
     files take a SEPARATE path and SKIP componentize/inject_params (a handler's `view` is a plain
     function, not a component). We dispatch by SHAPE: a `load` is an SPA handler (fuse load/view ->
     serve+boot); a `submit` is a server-rendered FORM handler (view/submit -> get/post/serve). Sibling
     modules in the same lib (e.g. the route-gen-generated routes.ml) define neither -> the normal path. *)
  if !method_mode then
    (* methods: derive the contract + lower the filename-named fn to Pulse.method_. SKIPS componentize. A method is a .mlx,
       which the browser's library copies; a plain .ml beside it is a helper of the server's. *)
    let str = if Filename.check_suffix (input_fname str) ".mlx" then desugar_method str else str in
    let str = if !data_client then browser_copy ~always:[ handler_name str ] ~others:`Leaves str else str in
    Hunt_ppx_rules.doctests (mapper#structure (desugar_blocks str))
  else if !handler_mode && List.exists (item_defines "load") str then
    let str = desugar_handler str in
    let str = if !conn_client then browser_copy ~always:[ "boot" ] ~others:`Leaves str else str in
    Hunt_ppx_rules.doctests (mapper#structure (desugar_blocks str))
  else if !handler_mode && List.exists (item_defines "submit") str then
    Hunt_ppx_rules.doctests (mapper#structure (desugar_blocks (desugar_form_handler str)))
  else
    let str =
      if !data_client || !conn_client then browser_copy ~always:[ "view"; "make" ] ~others:`Stays (without_the_shell str) else str
    in
    Hunt_ppx_rules.doctests (componentize (inject_params (mapper#structure (desugar_blocks str))))
(* register the MLX transform (whole-structure) + the inline test rules (context-free) in
   ONE driver, so a library using (pps fennec.fur.ppx) pays ONE ppx process for both *)
(* ONE driver for the whole component pipeline: MLX/JSX sugar (impl) + inline tests (hunt rules) +
   the typed-collection deriver & [%fields] projections (collection rules). [(pps fennec.fur.ppx)]
   alone gives all of it — no extra pps entry, no extra ppx subprocess. *)
(* force the [model] + [collection] derivers to register (they auto-register on load) — all three sift
   DX modules live in fennec.pulse.sift.ppx.rules now *)
let () = ignore Sift_ppx_rules.deriver_model
let () = ignore Collection_deriver.deriver

let () = Driver.register_transformation "iso_jsx" ~impl
    ~rules:(Hunt_ppx_rules.rules @ Sift_mongo_ppx_rules.rules)
