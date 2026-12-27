open Ppxlib
open Ast_builder.Default
module Facts = Fennec_layout.Facts

let binds_paths name = name = Some "Paths"

(* whether [Paths] is something of the author's in this file *)
let is_theirs str =
  let found = ref false in
  let visit =
    object
      inherit Ast_traverse.iter as super
      method! module_binding it = if binds_paths it.pmb_name.txt then found := true; super#module_binding it
      method! expression e = (match e.pexp_desc with Pexp_letmodule ({ txt; _ }, _, _) when binds_paths txt -> found := true | _ -> ()); super#expression e
    end
  in
  visit#structure str;
  !found

let call ~loc (address : Facts.address) =
  let hole (name, value) = pexp_tuple ~loc [ estring ~loc name; evar ~loc value ] in
  let at = [%expr Fur.Router.at [%e estring ~loc address.base] [%e estring ~loc address.pattern] [%e elist ~loc (List.map hole address.holes)]] in
  if address.holes = [] then [%expr fun () -> [%e at]]
  else List.fold_right (fun (_, value) body -> pexp_fun ~loc (Labelled value) None (ppat_var ~loc { txt = value; loc }) body) address.holes at

let lower (facts : Facts.t) str =
  let is_changed = ref false in
  let visit =
    object
      inherit Ast_traverse.map as super

      method! expression e =
        match e.pexp_desc with
        | Pexp_ident { txt = Ldot (Ldot (Lident "Paths", app), name); loc } -> (
          match List.find_opt (fun (address : Facts.address) -> address.app = app && address.name = name) facts.addresses with
          | Some address -> is_changed := true; { (call ~loc:{ loc with loc_ghost = true } address) with pexp_loc = e.pexp_loc }
          (* there is no such page, and the compiler says so, with the names that are nearly the same *)
          | None -> e)
        | _ -> super#expression e
    end
  in
  let lowered = visit#structure str in
  if !is_changed && not (is_theirs str) then lowered else str

let%test "an address is written where it is named; one that is not there, and somebody's own Paths, stay as they are" =
  let facts =
    { (Facts.of_string "") with addresses = [ { app = "Shop"; name = "order_id"; base = "/s"; pattern = "/order/:id"; holes = [ ("id", "id") ] }; { app = "Shop"; name = "root"; base = "/s"; pattern = "/"; holes = [] } ] }
  in
  let lowered text = String.concat " " (List.filter (( <> ) "") (String.split_on_char ' ' (String.map (function '\n' -> ' ' | c -> c) (Pprintast.string_of_structure (lower facts (Parse.implementation (Lexing.from_string text))))))) in
  lowered "let a = Paths.Shop.order_id ~id:b" = "let a = (fun ~id -> Fur.Router.at \"/s\" \"/order/:id\" [(\"id\", id)]) ~id:b"
  && lowered "let a = Paths.Shop.root ()" = "let a = (fun () -> Fur.Router.at \"/s\" \"/\" []) ()"
  && lowered "let a = Paths.Shop.ordr ()" = "let a = Paths.Shop.ordr ()"
  && lowered "module Paths = X let a = Paths.Shop.root ()" = "module Paths = X let a = Paths.Shop.root ()"
