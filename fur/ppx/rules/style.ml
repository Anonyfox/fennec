open Ppxlib

(** [[%%style {css| .card { padding: 1rem } |css}]] is a component's colocated, scoped CSS: written in
    the component file it styles (nesting allowed), its class names scoped to that component so styles
    never leak, bundled into the app's stylesheet. *)
let take str =
  let css item =
    match item.pstr_desc with
    | Pstr_extension (({ txt = "style"; _ }, PStr [ { pstr_desc = Pstr_eval ({ pexp_desc = Pexp_constant (Pconst_string (css, _, Some _)); _ }, _); _ } ]), _) ->
      Either.Left css
    | Pstr_extension (({ txt = "style"; loc }, _), _) ->
      Location.raise_errorf ~loc "fur: styles are written as they are in a stylesheet, in [%%%%style {css| .card { padding: 1rem } |css}]"
    | _ -> Either.Right item
  in
  match List.partition_map css str with [], str -> (None, str) | styles, str -> (Some (Fur_tools.Styles.scope styles), str)
