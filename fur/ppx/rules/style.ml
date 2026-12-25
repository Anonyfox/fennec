open Ppxlib

let scope css = "fur-" ^ String.sub (Digest.to_hex (Digest.string css)) 0 6

(** [[%%style {scss| .card { padding: 1rem } |scss}]] is a component's colocated, scoped CSS: written in
    the component file it styles (SCSS nesting allowed), its class names scoped to that component so styles
    never leak, bundled into the app's stylesheet. *)
let take str =
  let css item =
    match item.pstr_desc with
    | Pstr_extension (({ txt = "style"; _ }, PStr [ { pstr_desc = Pstr_eval ({ pexp_desc = Pexp_constant (Pconst_string (css, _, _)); _ }, _); _ } ]), _) ->
      Some css
    | _ -> None
  in
  let is_style item = match item.pstr_desc with Pstr_extension (({ txt = "style"; _ }, _), _) -> true | _ -> false in
  let last = List.fold_left (fun last item -> match css item with None -> last | css -> css) None str in
  (Option.map scope last, List.filter (fun item -> not (is_style item)) str)
