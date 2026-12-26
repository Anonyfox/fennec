open Ppxlib
open Fur_ppx_rules
open Ast_builder.Default

let by_hand =
  { For_the_server.function_ = "method_"; argument = "server"; instead = "a file of web/methods/, whose `call` stays on the server" }

(** [let call ~(card : string) ~(before : string) me : unit = Cards.move me card ~before] defines a method: what components may do or ask on the
    server, one file each in web/methods/. To call a method from the client, [Move_card.call ~card ~before] is a signal: [None] until the answer is
    there (show a loading state for the method), then [Some (Ok …)] or [Some (Error (code, reason))]. The labelled arguments are what it sends, by
    their names and with their types, then comes what [access] has proved ([let access = signed_in]: only signed in users may call it, the others
    are denied), and the type it returns is what the browser gets back. *)

(** [let optimistic ~card ~before = Card.save …] is what the page shows meanwhile: the client's simulation of a method, optimistic UI, latency
    compensation, Meteor's stub. The browser does this to the rows it has at once, before the server answers, and takes it back if the server
    refuses. It never runs on the server. *)

(** [let[@limit 10, 1.] call ~(room : string) … = …] rate-limits a method per caller: a burst of 10, then one a second. *)

let names = [ "access"; "call"; "optimistic" ]
let usage = "let call ~(card : string) me : unit = …, with what the browser sends by its name and its type, and then what `access` has proved, () where that is nothing"
let refuse = Wire.refuse

let as_it_was =
  [ ("optimistic", "write it as a function with the arguments it wants: let optimistic ~text = …");
    ("authorize", "who may is said by `access`: let access = signed_in, or let access ~id = Access.own_order ~id") ]

let first_of str = (List.hd str).pstr_loc
let one name str =
  match List.filter (Tree.defines name) str with
  | [] -> None
  | [ ({ pstr_desc = Pstr_value (Nonrecursive, [ vb ]); _ } as item) ] -> Some (item, vb)
  | [ { pstr_loc; _ } ] -> refuse pstr_loc "`%s` stands by itself, without `rec` and `and`" name
  | _ :: { pstr_loc; _ } :: _ -> refuse pstr_loc "this is a second `%s`, and only one of them could count" name

let needs name ~that str = match one name str with Some it -> it | None -> refuse (first_of str) "%s" that

let access ~what str =
  needs "access" str
    ~that:(what ^ " says who may: let access = signed_in, let access = may Access.publish, a function that proves it, let access ~id = Access.own_order ~id, or let access = public")

let lower str =
  let name = Tree.name_of_file str in
  let loc = Location.none in
  List.iter
    (fun item ->
      match item.pstr_desc with
      | Pstr_extension (({ txt; loc }, _), _) -> Option.iter (refuse loc "%s") (List.assoc_opt txt as_it_was)
      | _ -> ())
    str;
  Wire.refuse_slips ~names str;
  let _, called = needs "call" str ~that:("a file of web/methods/ says what is done: " ^ usage) in
  let asked, _ = access ~what:"a method" str in
  Limit_of.refuse_elsewhere ~but:[ "call" ] str;
  let does = called.pvb_expr in
  let wire = Wire.read ~name:"call" ~usage does in
  let result =
    match does.pexp_desc with
    | Pexp_function (_, Some (Pconstraint typ), _) -> typ
    | Pexp_function _ -> refuse called.pvb_pat.ppat_loc "say what `call` returns, since the browser reads it from here: %s" usage
    | _ -> refuse does.pexp_loc "`call` is a function: %s" usage
  in
  let part = Wire.known ~name:"access" ~source:"call" wire in
  let guard, question = Access_file.of_the_wire ~part asked in
  let optimistic = Option.map (fun (_, vb) -> vb.pvb_expr) (one "optimistic" str) in
  let stub =
    Option.map
      (fun e ->
        let guess = Wire.call ~name:"optimistic" ~source:"call" ~usage:"with the arguments it wants: let optimistic ~card = …" ~plain:[] wire e in
        [%expr fun writes [%p Wire.pattern ~loc ~uses:[ e ] wire] -> Fennec_pulse_live_client.Coll_writer.with_sim writes (fun () -> ignore [%e guess])])
      optimistic
  in
  (* no name that anybody could write *)
  let own = "does call" in
  let server =
    let run = Wire.call ~called:own ~name:"call" ~source:"call" ~usage ~plain:[ [%expr proved] ] wire does in
    let run = [%expr let proved = [%e question] in [%e run]] in
    let run =
      match Limit_of.read called.pvb_attributes with
      | Some (_, burst, per_second) ->
        [%expr Fennec_pulse_live_client.Pulse.limit ~name:[%e estring ~loc name] ~burst:[%e burst] ~per_second:[%e per_second] (); [%e run]]
      | None -> run
    in
    [%expr fun _ [%p Wire.pattern ~loc ~uses:[ does ] wire] -> [%e run]]
  in
  let given = [ (Nolabel, estring ~loc name); (Labelled "args", Wire.args ~loc wire); (Labelled "result", Wire.codec result) ] in
  let stub = match stub with Some stub -> [ (Labelled "stub", stub) ] | None -> [] in
  let declared = pexp_apply ~loc [%expr Fennec_pulse_live_client.Pulse.method_] (given @ stub @ [ (Labelled "server", server); (Nolabel, [%expr ()]) ]) in
  let as_the_browser_calls_it =
    [ [%stri let declared = [%e declared]];
      pstr_value ~loc Nonrecursive
        [ value_binding ~loc ~pat:(ppat_var ~loc:called.pvb_pat.ppat_loc { txt = "call"; loc = called.pvb_pat.ppat_loc })
            ~expr:(Wire.taking ~loc wire [%expr Fennec_pulse_live_client.Pulse.call declared [%e Wire.values ~loc wire]]) ] ]
  in
  let proved = ref false in
  let of_one item =
    if item == asked then (proved := true; guard)
    else if Tree.defines "call" item then
      let body = if !proved then Called.typed ~from:Access_file.typed does else does in
      [ { item with pstr_desc = Pstr_value (Nonrecursive, [ value_binding ~loc ~pat:(pvar ~loc own) ~expr:[%expr let open Fennec.In_reach in [%e body]] ]) } ]
    else [ item ]
  in
  (* what a function uses stands above it, so all of this stands below the last of them *)
  let is_ours item = List.exists (fun name -> Tree.defines name item) names in
  let rec go below = function
    | [] -> below
    | item :: above when is_ours item -> List.concat_map of_one (List.rev (item :: above)) @ as_the_browser_calls_it @ below
    | item :: above -> go (item :: below) above
  in
  go [] (List.rev str)
