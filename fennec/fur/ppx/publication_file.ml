open Ppxlib
open Ast_builder.Default

(** [let query ~(board : string) = Card.query ~where ~sort ()] is a publication: it publishes live data, one file each in web/publications/. A
    component subscribes to it with [Cards_of_board.live ~board] and has the rows in the first HTML, and from then on as they change;
    [Cards_of_board.ready ~board] says whether the server has sent them. It runs on both sides, so what is changed in the browser is seen at once. With
    a [~limit] it is a window of them, and with [~total:true] there is [Cards_of_board.total ~board]. *)

(** [let visible me = …] restricts a publication to what belongs to the user who watches: which rows they may see, their own documents
    with [Card.([%q owner = me])], and everything for an admin with [[]]. It gets what [access] has proved, and is the server's alone. *)

(** [let show me (row : Card.t) = { row with note = "" }] is a row as whoever watches may see it: hides single fields. It is the server's alone. *)

let names = [ "access"; "query"; "visible"; "show" ]
let of_the_browser = [ "query"; "live"; "ready"; "total" ]
let query_usage = "with the arguments that a component gives, by their names and with their types: let query ~(board : string) = Card.query …, or let query () = …"

(* whether the rows are counted, too *)
let counts e =
  let found = ref false in
  let visit =
    object
      inherit Ast_traverse.iter as super
      method! expression e =
        (match e.pexp_desc with Pexp_apply (_, args) -> if List.exists (function (Labelled "total" | Optional "total"), _ -> true | _ -> false) args then found := true | _ -> ());
        super#expression e
    end
  in
  visit#expression e;
  !found

let lower ~browser str =
  let loc = Location.none in
  Wire.refuse_slips ~names str;
  let _, queried = Method_file.needs "query" str ~that:("a file of web/publications/ says which rows it is: `query` is written " ^ query_usage) in
  let asked, _ = Method_file.access ~what:"a publication" str in
  Limit_of.refuse_elsewhere ~but:[] str;
  let query = queried.pvb_expr in
  let wire = Wire.read ~name:"query" ~usage:"which `visible` gets" query in
  let guard, question = Access_file.of_the_wire ~part:(Wire.known ~name:"access" ~source:"query" wire) asked in
  let rows = Wire.call ~name:"query" ~source:"query" ~usage:query_usage ~plain:[] wire query in
  let publication = [%stri let publication = Fennec_pulse_live_client.Pulse.Publication.define [%e estring ~loc (Fur_ppx_rules.Tree.name_of_file str)] ~params:[%e Wire.args ~loc wire]] in
  let given = Wire.values ~loc wire in
  let watches name body = pstr_value ~loc Nonrecursive [ value_binding ~loc ~pat:(ppat_var ~loc { txt = name; loc = queried.pvb_pat.ppat_loc }) ~expr:(Wire.taking ~loc wire body) ] in
  let of_a_component =
    [ publication;
      watches "live" [%expr Fennec_pulse_live_client.Rows.live publication [%e given] [%e rows]];
      watches "ready" [%expr Fennec_pulse_live_client.Rows.subscribe publication [%e given]] ]
    @ if counts query then [ watches "total" [%expr Fennec_pulse_live_client.Rows.total publication [%e given]] ] else []
  in
  (* made for both sides, so that both are told of the same mistakes *)
  let of_the_server =
    let taken uses = Wire.pattern ~loc ~uses wire in
    let narrows name ~usage ~plain =
      match Method_file.one name str with
      | None -> []
      | Some (_, vb) ->
        let run = Wire.call ~name ~source:"query" ~usage ~plain:([%expr proved] :: plain) wire vb.pvb_expr in
        let row = List.fold_right (fun value rest -> pexp_fun ~loc Nolabel None (match value.pexp_desc with Pexp_ident { txt = Lident name; _ } -> pvar ~loc name | _ -> ppat_any ~loc) rest) plain run in
        [ (Labelled name, [%expr fun [%p taken [ vb.pvb_expr ]] proved -> [%e row]]) ]
    in
    let access = [%expr fun [%p taken [ (let _, vb = Method_file.access ~what:"a publication" str in vb.pvb_expr) ]] -> [%e question]] in
    let published =
      pexp_apply ~loc [%expr Fennec.Pulse.publish]
        ([ (Nolabel, [%expr publication]); (Labelled "access", access) ]
        @ narrows "visible" ~plain:[] ~usage:"with what `access` has proved: let visible me = Card.([%q owner = me])"
        @ narrows "show" ~plain:[ [%expr row] ] ~usage:"with what `access` has proved and a row: let show me (card : Card.t) = …"
        @ [ (Nolabel, [%expr fun [%p taken [ query ]] -> [%e rows]]) ])
    in
    [ [%stri let () = [%e published]] ]
  in
  let proved = ref false in
  let is name item = Fur_ppx_rules.Tree.defines name item in
  let of_one item =
    if item == asked then (proved := true; if browser then [] else guard)
    else if is "visible" item || is "show" item then
      if browser then []
      else
        Fur_ppx_rules.Tree.map_bindings
          (fun vb ->
            let body = if !proved then Called.typed ~from:Access_file.typed vb.pvb_expr else vb.pvb_expr in
            { vb with pvb_expr = [%expr let open Fennec.In_reach in [%e body]] })
          [ item ]
    else [ item ]
  in
  let rec go below = function
    | [] -> below
    | item :: above when List.exists (fun name -> is name item) names ->
      List.concat_map of_one (List.rev (item :: above)) @ of_a_component @ (if browser then [] else of_the_server) @ below
    | item :: above -> go (item :: below) above
  in
  go [] (List.rev str)
