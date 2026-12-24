(* An attribute that the deriver does not know would do nothing at all, and nobody would be told. So it is a mistake, at its place,
   with the names that there are. *)

open Ppxlib

let told source =
  match Driver.map_structure (Parse.implementation (Lexing.from_string source)) with
  | exception e -> (
      match Location.Error.of_exn e with
      | Some error ->
          let loc = Location.Error.get_location error in
          Some (String.sub source loc.loc_start.pos_cnum (loc.loc_end.pos_cnum - loc.loc_start.pos_cnum), Location.Error.message error)
      | None -> raise e)
  | _ -> None

let contains text part =
  let n = String.length part in
  let rec from i = i + n <= String.length text && (String.sub text i n = part || from (i + 1)) in
  from 0

let refused source place words =
  match told source with
  | Some (at, message) when at = place && List.for_all (contains message) words -> ()
  | Some (at, message) -> Printf.printf "%s\n  is told at %S: %s\n" source at message; exit 1
  | None -> Printf.printf "%s\n  is not told\n" source; exit 1

let taken source = match told source with None -> () | Some (_, message) -> Printf.printf "%s\n  is refused: %s\n" source message; exit 1

let () =
  ignore (Sift_ppx_rules.deriver_model, Collection_deriver.deriver);
  refused "type t = { name : string; [@max_length 30] } [@@deriving model]" "[@max_length 30]" [ "no [@max_length] for a field"; "[@max_len]"; "[@default]" ];
  refused "type t = { id : string; mail : string [@unique] } [@@deriving collection ~name:\"foxes\"]" "[@unique]" [ "[%index unique name]" ];
  refused "type t = { tags : (string[@max_len 3]) list } [@@deriving model]" "[@max_len 3]" [ "belongs to the field" ];
  refused "type t = { name : string } [@@index name] [@@deriving model]" "[@@index name]" [ "no [@@index] for a model"; "[%index name]" ];
  refused "type t = Red | Blue [@title \"Sky\"] [@@deriving model]" "[@title \"Sky\"]" [ "[@name]"; "[@label]" ];
  refused "type t = { id : string; [@trim] } [@@deriving model]" "id : string; [@trim]" [ "the _id of the document" ];
  refused "type t = { city : string option; [@default \"Oslo\"] } [@@deriving model]" "city : string option; [@default \"Oslo\"]" [ "is an option" ];
  refused "type t = { name : string; [@max_items 3] } [@@deriving model]" "name : string; [@max_items 3]" [ "are for a list" ];
  taken "type t = { rank : int; [@min 1] [@default 1] [@deprecated \"use score\"] (** how good *) } [@@deriving model]";
  taken "type t = { rank : int; [@yojson.key \"r\"] } [@@deriving model]";
  (* beside another deriver it may be one of that *)
  let (_ : Deriving.t) = Deriving.add "other" ~str_type_decl:(Deriving.Generator.V2.make_noarg (fun ~ctxt:_ _ -> [])) in
  taken "type t = { rank : int; [@printer show_rank] } [@@deriving model, other]";
  print_endline "attributes that do not exist are told: OK"
