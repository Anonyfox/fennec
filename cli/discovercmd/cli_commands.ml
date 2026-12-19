(* The `fennec` commands as discover items, read off cli/fennec.ml's cmdliner tree.

   The snapshot is linked INTO the fennec binary, so it cannot come from running `fennec --help`: the
   source is parsed instead (ppxlib, the same parser the .mli extraction uses). Per top-level binding:
   every [Cmd.info "name" ~doc ~man] is a command; a [Cmd.group (Cmd.info "g" …)] in the binding makes
   its other commands subcommands ("fennec agent wait"). [~doc] / [~man] are string or list literals,
   or a [let doc = …] / [let man = …] earlier in the same binding (the nearest one wins). A man page's
   [`P] / [`I] paragraphs become the item's doc (after the one-line [doc]); its [`Pre] lines are the
   worked examples — the item's signature, and Example evidence. A binding with ONE command also
   contributes its flags' docs ([Arg.info [ "r"; "resize" ] ~doc]). [~docs:"INTERNAL COMMANDS"] (the
   build plumbing dune runs) and "__"-prefixed commands are left out. *)

open Ppxlib
open Discover_model

(* cmdliner markup → plain text: $(b,x) / $(i,x) → x; $(tname) / $(mname) → [name] *)
let plain ~name s =
  let b = Buffer.create (String.length s) in
  let n = String.length s in
  let rec go i =
    if i >= n then ()
    else if i + 1 < n && s.[i] = '$' && s.[i + 1] = '(' then (
      match String.index_from_opt s (i + 2) ')' with
      | None -> Buffer.add_char b s.[i]; go (i + 1)
      | Some j ->
        let inner = String.sub s (i + 2) (j - i - 2) in
        (match String.index_opt inner ',' with
         | Some k -> Buffer.add_string b (String.sub inner (k + 1) (String.length inner - k - 1))
         | None -> Buffer.add_string b (if inner = "tname" || inner = "mname" then name else inner));
        go (j + 1))
    else (Buffer.add_char b s.[i]; go (i + 1))
  in
  go 0;
  Buffer.contents b

let rec string_lit e =
  match e.pexp_desc with
  | Pexp_constant (Pconst_string (s, _, _)) -> Some s
  | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "^"; _ }; _ }, [ (_, a); (_, b) ]) -> (
    match (string_lit a, string_lit b) with Some a, Some b -> Some (a ^ b) | _ -> None)
  | _ -> None

(* a list literal's elements; [a @ b] contributes the literal parts (a shared tail bound elsewhere,
   like a common "see also" section, is not this command's own text) *)
let rec list_lit e =
  match e.pexp_desc with
  | Pexp_construct ({ txt = Lident "::"; _ }, Some { pexp_desc = Pexp_tuple [ hd; tl ]; _ }) -> hd :: list_lit tl
  | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident "@"; _ }; _ }, [ (_, a); (_, b) ]) -> list_lit a @ list_lit b
  | _ -> []

(* man blocks → (prose paragraphs, example lines) *)
let man_blocks e =
  List.fold_left
    (fun (prose, examples) block ->
      match block.pexp_desc with
      | Pexp_variant ("P", Some arg) -> (match string_lit arg with Some s -> (s :: prose, examples) | None -> (prose, examples))
      | Pexp_variant ("I", Some { pexp_desc = Pexp_tuple [ a; b ]; _ }) -> (
        match (string_lit a, string_lit b) with Some a, Some b -> ((a ^ ": " ^ b) :: prose, examples) | _ -> (prose, examples))
      | Pexp_variant ("Pre", Some arg) -> (match string_lit arg with Some s -> (prose, s :: examples) | None -> (prose, examples))
      | _ -> (prose, examples))
    ([], []) (list_lit e)
  |> fun (p, x) -> (List.rev p, List.rev x)

let is_ident path e = match e.pexp_desc with Pexp_ident { txt; _ } -> Longident.name txt = path | _ -> false

type info = { name : string; doc : expression option; man : expression option; internal : bool; line : int; offset : int }

let info_of e =
  match e.pexp_desc with
  | Pexp_apply (f, args) when is_ident "Cmd.info" f -> (
    let labelled l = List.find_map (function Labelled x, v when x = l -> Some v | _ -> None) args in
    match List.find_map (function Nolabel, v -> string_lit v | _ -> None) args with
    | Some name ->
      Some
        { name;
          doc = labelled "doc";
          man = labelled "man";
          internal = (match Option.bind (labelled "docs") string_lit with Some d -> d = "INTERNAL COMMANDS" | None -> false);
          line = e.pexp_loc.loc_start.pos_lnum;
          offset = e.pexp_loc.loc_start.pos_cnum }
    | None -> None)
  | _ -> None

(* one top-level binding's harvest *)
type scan = {
  mutable infos : info list;
  mutable group : string option;  (* the binding's own [Cmd.group (Cmd.info g …)] *)
  mutable group_internal : bool;
  mutable lets : (string * int * expression) list;  (* [let doc|man = e], with its offset *)
  mutable flags : string list;  (* "-r, --resize: Resize: …" *)
}

let scan_binding (body : expression) =
  let s = { infos = []; group = None; group_internal = false; lets = []; flags = [] } in
  let it =
    object
      inherit Ast_traverse.iter as super

      method! value_binding vb =
        (match vb.pvb_pat.ppat_desc with
         | Ppat_var { txt = ("doc" | "man") as v; _ } -> s.lets <- (v, vb.pvb_loc.loc_start.pos_cnum, vb.pvb_expr) :: s.lets
         | _ -> ());
        super#value_binding vb

      method! expression e =
        (match info_of e with Some i -> s.infos <- i :: s.infos | None -> ());
        (match e.pexp_desc with
         | Pexp_apply (f, (Nolabel, first) :: _) when is_ident "Cmd.group" f -> (
           match info_of first with
           | Some i -> s.group <- Some i.name; s.group_internal <- i.internal
           | None -> ())
         (* [Arg.info names ~doc], usually written [Arg.(… & info names ~doc)] — the bare [info] under the
            local open; its string-LIST first argument tells it from a [Cmd.info] *)
         | Pexp_apply (f, args) when is_ident "Arg.info" f || is_ident "info" f -> (
           let names = match List.find_map (function Nolabel, v -> Some (list_lit v) | _ -> None) args with Some l -> List.filter_map string_lit l | None -> [] in
           let doc = List.find_map (function Labelled "doc", v -> string_lit v | _ -> None) args in
           match (names, doc) with
           | _ :: _, Some d ->
             let flag n = if String.length n = 1 then "-" ^ n else "--" ^ n in
             s.flags <- (String.concat ", " (List.map flag names) ^ ": " ^ d) :: s.flags
           | _ -> ())
         | _ -> ());
        super#expression e
    end
  in
  it#expression body;
  { s with infos = List.rev s.infos; flags = List.rev s.flags }

(* [~doc] / [~man] resolved: a literal, or the nearest [let doc|man] before the Cmd.info *)
let resolve s ~var ~offset = function
  | None -> None
  | Some e -> (
    match e.pexp_desc with
    | Pexp_ident { txt = Lident v; _ } when v = var ->
      s.lets
      |> List.filter (fun (n, o, _) -> n = var && o < offset)
      |> List.sort (fun (_, a, _) (_, b, _) -> compare b a)
      |> (function (_, _, e) :: _ -> Some e | [] -> None)
    | _ -> Some e)

let sentence s =
  let s = String.trim s in
  if s = "" then s else match s.[String.length s - 1] with '.' | '!' | '?' | ':' -> s | _ -> s ^ "."

let items_of_binding ~file (body : expression) : public_item list * evidence list =
  let s = scan_binding body in
  if s.group_internal then ([], [])
  else
    let single = List.length s.infos = 1 in
    s.infos
    |> List.filter (fun i -> (not i.internal) && i.name <> "fennec" && not (String.length i.name >= 2 && String.sub i.name 0 2 = "__"))
    |> List.map (fun i ->
           let path =
             match s.group with
             | Some g when g <> i.name -> Printf.sprintf "fennec %s %s" g i.name
             | _ -> "fennec " ^ i.name
           in
           let name = path in
           let doc = Option.bind (resolve s ~var:"doc" ~offset:i.offset i.doc) string_lit |> Option.map (plain ~name) in
           let prose, examples =
             match resolve s ~var:"man" ~offset:i.offset i.man with Some m -> man_blocks m | None -> ([], [])
           in
           let prose = List.map (plain ~name) prose and examples = List.map (fun x -> String.trim (plain ~name x)) examples in
           let flags = if single then List.map (plain ~name) s.flags else [] in
           let body =
             String.concat "\n\n"
               (List.filter (( <> ) "")
                  [ Option.fold ~none:"" ~some:sentence doc;
                    String.concat "\n\n" prose;
                    (match flags with [] -> "" | fs -> "Options:\n" ^ String.concat "\n" fs) ])
           in
           let source = Source_ref.make ~path:file ~line:i.line () in
           let id = command_id path in
           let item =
             { id; package = "fennec-cli"; library = "fennec-cli"; path; kind = Command;
               signature = (match examples with [] -> None | xs -> Some (String.concat "\n" xs));
               doc = (if body = "" then None else Some body);
               source }
           in
           let evidence =
             match examples with
             | [] -> []
             | xs ->
               let text = String.concat "\n" xs in
               [ { id = Printf.sprintf "example:%s#%s" id (String.sub (Digestif.SHA1.(to_hex (digest_string text))) 0 6);
                   (* captioned with the command's purpose: the examples show THAT, so a task phrased by
                      intent ("create a new app") finds them, not only one naming the command *)
                   kind = Example; package = "fennec-cli";
                   label = (match doc with Some d -> path ^ " — " ^ d | None -> path ^ " examples");
                   text; apis = [ id ]; source } ]
           in
           (item, evidence))
    |> List.split
    |> fun (items, evs) -> (items, List.concat evs)

(** [extract ~file ~contents] — the commands (and their example evidence) defined in [contents], the
    text of the CLI's main source [file] (repo-relative, for source refs). Unparseable text yields none. *)
let extract ~file ~contents : public_item list * evidence list =
  match Parse.implementation (Lexing.from_string contents) with
  | exception _ -> ([], [])
  | str ->
    str
    |> List.concat_map (fun (si : structure_item) ->
           match si.pstr_desc with Pstr_value (_, vbs) -> List.map (fun vb -> items_of_binding ~file vb.pvb_expr) vbs | _ -> [])
    |> List.split
    |> fun (items, evs) -> (List.concat items, List.concat evs)

(* ──── tests ──── *)

let src =
  {|
let image_cmd =
  let resize = Arg.(value & opt int 0 & info [ "r"; "resize" ] ~doc:"Resize to $(b,W) wide.") in
  let doc = "Convert and resize images" in
  let man = [ `S "DESCRIPTION"; `P "Local processing, no $(b,ImageMagick)."; `Pre "  fennec image a.jpg b.webp -r 800  # resize" ] @ shared in
  Cmd.v (Cmd.info "image" ~doc ~man) Term.(const go $ resize)

let agent_cmd =
  let wait = Cmd.v (Cmd.info "wait" ~doc:"Wait for the next verdict") t in
  let doc = "Drive the agent fastlane" in
  Cmd.group (Cmd.info "agent" ~doc) [ wait ]

let plumbing_cmd = Cmd.v (Cmd.info "route-gen" ~doc:"emit routes" ~docs:"INTERNAL COMMANDS") t
let hidden_cmd = Cmd.v (Cmd.info "__worker" ~doc:"x") t
let main = Cmd.group (Cmd.info "fennec" ~doc:"the CLI") [ image_cmd ]
|}

let items, evidence = extract ~file:"cli/fennec.ml" ~contents:src
let find path = List.find_opt (fun (i : public_item) -> i.path = path) items

let%test "a command carries its doc, man prose, flags and examples, markup stripped" =
  match find "fennec image" with
  | Some i ->
    let doc = Option.value i.doc ~default:"" in
    i.kind = Command && i.id = "cmd:fennec-image"
    && Fennec_hunt_unit.str_contains doc "Convert and resize images."
    && Fennec_hunt_unit.str_contains doc "no ImageMagick."
    && Fennec_hunt_unit.str_contains doc "-r, --resize: Resize to W wide."
    && i.signature = Some "fennec image a.jpg b.webp -r 800  # resize"
  | None -> false

let%test "group members are subcommands; the group is a command; plumbing, hidden and the root are not" =
  Option.is_some (find "fennec agent wait")
  && Option.map (fun (i : public_item) -> i.doc) (find "fennec agent") = Some (Some "Drive the agent fastlane.")
  && List.length items = 3

let%test "a command's man examples are Example evidence pointing at it" =
  match evidence with
  | [ e ] -> e.kind = Example && e.apis = [ "cmd:fennec-image" ]
  | _ -> false
