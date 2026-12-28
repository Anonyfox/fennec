open Fur_js

module Addresses = Fennec_texts.Addresses
module Names = Map.Make (String)

(* The names of this language alone: a link into another one says the names of the code, and the server leads from there to its own. *)
let names_of texts =
  let prefix = Fennec_texts.key ~context:Addresses.context "" in
  let from = String.length prefix in
  let keys = call (get window "Object") "keys" [| texts |] in
  let add (said, meant) i =
    let key = to_text (get keys (string_of_int i)) in
    if not (String.starts_with ~prefix key) then (said, meant)
    else
      let (name, address), (back, code) = Addresses.pair ~encode:Fur.Url.encode (String.sub key from (String.length key - from), to_text (get texts key)) in
      (Names.add name address said, Names.add back code meant)
  in
  let said, meant = List.fold_left add (Names.empty, Names.empty) (List.init (int_of_float (to_number (get keys "length"))) Fun.id) in
  { Addresses.said = (fun name -> Names.find_opt name said); meant = (fun name -> Names.find_opt name meant) }

let speak_addresses lang names =
  let path () = Fur.Url.plain (to_text (get (get window "location") "pathname")) in
  match Addresses.before lang (path ()) with
  | None -> fun _ -> None
  | Some below ->
    let of_ it = if it = lang then names else None in
    let read = Addresses.read ~below:[ below ] of_ in
    Fur.Router.spelling := { read; write = Addresses.write ~below:[ below ] of_ };
    fun other -> Some (if other = lang then path () else Addresses.in_another ~below lang other (read (path ())))

let start () =
  let html = get document "documentElement" in
  let said name = Option.value (attribute html name) ~default:"en" in
  let lang = said "lang" and all = String.split_on_char ' ' (said "data-langs") in
  match there (get window "fennec_texts") with
  | None -> Fennec_texts.source := { !Fennec_texts.source with lang = (fun () -> lang); all; here = speak_addresses lang None }
  | Some table ->
    let texts = get table "texts" in
    let find key =
      match there (get texts key) with
      | None -> None
      | Some it -> (
        match there (get it "pop") with
        | None -> Some [| to_text it |]
        | Some _ -> Some (Array.init (int_of_float (to_number (get it "length"))) (fun i -> to_text (get it (string_of_int i)))))
    in
    let form n = int_of_float (to_number (call table "form" [| number (float_of_int (abs n)) |])) in
    Fennec_texts.source := { lang = (fun () -> lang); all; find; form; here = speak_addresses lang (Some (names_of texts)) };
    Fur.Time.say := Fennec_texts.known
