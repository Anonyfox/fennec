open Fur_js

let start () =
  let html = get document "documentElement" in
  let said name = Option.value (attribute html name) ~default:"en" in
  let lang = said "lang" and all = String.split_on_char ' ' (said "data-langs") in
  match there (get window "fennec_texts") with
  | None -> Fennec_texts.source := { !Fennec_texts.source with lang = (fun () -> lang); all }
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
    Fennec_texts.source := { lang = (fun () -> lang); all; find; form };
    Fur.Time.say := Fennec_texts.known
