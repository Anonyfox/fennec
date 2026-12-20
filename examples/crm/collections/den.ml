(* A den — a company on the route, the record everything else hangs off: its people (fox.ml), its deals
   (deal.ml) and its timeline (entry.ml). [owner] is the rep whose patch it is (a user id) and
   [owner_handle] their name as the tables show it — copied here so a row renders without a second
   lookup. [batch] is the import that brought the den in ("" = typed in by hand): undoing an import
   removes exactly the dens it stamped. *)

let sizes = [ "burrow"; "warren"; "colony" ]

type t = {
  id : string;
  name : string; [@trim] [@non_empty "A den needs a name"] [@max_len (80, "Keep the name under 80 characters")]
  region : string; [@one_of (Region.all, "Not a region on the route")]
  size : string; [@one_of (sizes, "A den is a burrow, a warren or a colony")]
  tags : string list;
  phone : string; [@trim] [@max_len (40, "That phone number is too long")]
  owner : string;
  owner_handle : string;
  batch : string;
  created_at : float;
  updated_at : float;
}
[@@deriving collection ~name:"dens"]

let () = [%index owner; region; updated_at; batch]

let size_label = function "burrow" -> "Burrow" | "warren" -> "Warren" | "colony" -> "Colony" | s -> s

(* "Den of Thorns" and "den of thorns " are the same den: what the importer compares *)
let same_name a b = String.lowercase_ascii (String.trim a) = String.lowercase_ascii (String.trim b)

(* tags as typed: "water, rope ;  lamps" → ["water"; "rope"; "lamps"] (lowercased, no blanks, no repeats) *)
let tags_of_string s =
  String.split_on_char ';' (String.map (fun c -> if c = ',' then ';' else c) s)
  |> List.map (fun t -> String.lowercase_ascii (String.trim t))
  |> List.filter (( <> ) "")
  |> List.fold_left (fun acc t -> if List.mem t acc then acc else acc @ [ t ]) []

let tags_to_string tags = String.concat "; " tags
