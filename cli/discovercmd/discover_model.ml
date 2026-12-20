type confidence = High | Medium | Low | Conf_insufficient

let confidence_to_string = function
  | High -> "high"
  | Medium -> "medium"
  | Low -> "low"
  | Conf_insufficient -> "insufficient"

let confidence_of_string = function
  | "high" -> High
  | "medium" -> Medium
  | "low" -> Low
  | _ -> Conf_insufficient

(* [Command]: a `fennec` CLI command — its path is the command line ("fennec image"), read off
   cli/fennec.ml's cmdliner tree by {!Cli_commands}, so "resize an image" can answer with a tool, not
   only with an OCaml API. *)
(* [Syntax]: a piece of ppx surface ([let[@cron]], [[%q]], [let%test], [[@@deriving collection]]) — its
   path is the syntax head, read off the doc comment its ppx documents it with ({!Ppx_syntax}). *)
type item_kind = Module | Value | Type | Exception | Module_type | Command | Syntax

let kind_to_string = function
  | Module -> "module"
  | Value -> "value"
  | Type -> "type"
  | Exception -> "exception"
  | Module_type -> "module type"
  | Command -> "command"
  | Syntax -> "syntax"

let kind_of_string = function
  | "module" -> Module
  | "value" | "val" | "let" | "external" -> Value
  | "type" -> Type
  | "exception" -> Exception
  | "module type" -> Module_type
  | "command" -> Command
  | "syntax" -> Syntax
  | _ -> Value

type public_item = {
  id : string;
  package : string;
  library : string;
  path : string;
  kind : item_kind;
  signature : string option;
  doc : string option;
  source : Source_ref.t;
}

let starts_with s prefix = String.length s >= String.length prefix && String.sub s 0 (String.length prefix) = prefix

(* The public ENTRY POINTS an answer may recommend: the facades userland opens (Fennec / Paw / Fur /
   Pulse / Fennec_hunt) and the `fennec` commands. Internals (Fennec_*, Query.*, …) stay reachable via
   --browse, never the headline. The one definition retrieval, selection and presentation share. *)
let is_entry_point path =
  List.exists (starts_with path) [ "Fennec."; "Paw."; "Fur."; "Pulse."; "Fennec_hunt."; "fennec "; "let%"; "let[@"; "[@"; "[%" ]

(* commands and syntax are not module members: no module owns them, no source window "mentions" them by
   name — they carry their own evidence *)
let is_surface_item (kind : item_kind) = match kind with Command | Syntax -> true | _ -> false

(* what a card tells the reader to do with a surface item — a command is run, syntax is written; part of
   its purpose, so "write a browser test" prefers [let%browser] and "run the browser tests" [fennec test] *)
let surface_verb (kind : item_kind) = match kind with Command -> "run" | Syntax -> "write" | _ -> ""

(* an item's purpose: its doc's first line — for a surface item led by its verb *)
let purpose_line (i : public_item) =
  let line = match i.doc with Some d -> (match String.split_on_char '\n' d with l :: _ -> l | [] -> "") | None -> "" in
  if is_surface_item i.kind then surface_verb i.kind ^ " " ^ line else line

(* a command item's id: the command line with dashes, so `fennec discover --why cmd:fennec-image` needs
   no quoting *)
let command_id path = "cmd:" ^ String.map (function ' ' -> '-' | c -> c) path

type evidence_kind = Example | Test | Doctest | Route | Hazard

let evidence_kind_to_string = function
  | Example -> "example"
  | Test -> "test"
  | Doctest -> "doctest"
  | Route -> "route"
  | Hazard -> "hazard"

let evidence_kind_of_string = function
  | "example" -> Example
  | "test" -> Test
  | "doctest" -> Doctest
  | "route" -> Route
  | "hazard" -> Hazard
  | _ -> Example

type evidence = {
  id : string;
  kind : evidence_kind;
  package : string;
  label : string;
  text : string;
  apis : string list;
  source : Source_ref.t;
}

type package = {
  name : string;
  version : string;
  digest : string;
}

type posting = {
  term : string;
  refs : int array;
}

type snapshot = {
  schema_version : int;
  generated_at : string;
  packages : package list;
  public_items : public_item list;
  api_index : posting list;
  evidence : evidence list;
  evidence_index : posting list;
  api_evidence_index : posting list;
}

type source_claim = {
  id : string;
  label : string;
  source : Source_ref.t;
}

type answer = {
  summary : string;
  why : string list;
  starter : string option;
  copy_next : string list;
}

type card =
  | Plan of {
      task : string;
      answer : answer;
      steps : string list;
      uses : public_item list;
      evidence : evidence list;
      avoid : string list;
      confidence : confidence;
      reason : string;
      next : string list;
    }
  | Compare of {
      task : string;
      answer : answer;
      left : public_item;
      right : public_item;
      axis : string;
      left_when : string;
      right_when : string;
      evidence : evidence list;
      confidence : confidence;
      next : string list;
    }
  | Browse of {
      module_path : string;
      summary : string;
      items : public_item list;
      evidence : evidence list;
      next : string list;
    }
  | Why of {
      id : string;
      title : string;
      body : string list;
      source : Source_ref.t option;
      next : string list;
    }
  | Insufficient of {
      task : string;
      reason : string;
      suggestions : string list;
      inspect : source_claim list;
    }

type options = {
  json : bool;
  more : bool;
  query : string option;
  why : string option;
  browse : string option;
}
