let scalar = Fennec_fur_handler.Action.scalar

(* The inverse of [Fennec_web.Form.parse_assoc]: a typed value as the [(key, value)] pairs a form would submit for it —
   through the codec's own encoding, so an enum is its wire slug, a number its digits, a ticked box
   ["true"] (an unticked one sends nothing), a list repeated keys, a nested record dotted keys. *)
let wire_pairs (c : 'a Sift.t) (v : 'a) : (string * string) list =
  let rec pairs key (b : Bson.t) =
    match b with
    | Bson.Document kvs -> List.concat_map (fun (k, b) -> pairs (if key = "" then k else key ^ "." ^ k) b) kvs
    | Bson.Array xs -> List.filter_map (fun x -> Option.map (fun s -> (key, s)) (scalar x)) xs
    | b -> ( match scalar b with Some s -> [ (key, s) ] | None -> [])
  in
  pairs "" (Sift.to_bson c v)

type ctx = {
  sent : (string * string) list option;  (* what was submitted, if this answers a form that was sent *)
  stored : (string * string) list;
  flash : string option;
  alert : string option;
  errors : Sift.error list;
}

(* in the language of whoever filled it *)
let told = List.map (fun (e : Sift.error) -> { e with msg = Fennec_texts.known e.msg })

let ctx ?sent ?flash ?alert ?(errors = []) () = { sent; stored = []; flash; alert; errors = told errors }
let prefill form codec v = { form with stored = wire_pairs codec v }
let posted form = form.sent <> None

let flash form =
  let line cls attrs = function Some m -> [ Fur.h "p" (Fur.attr "class" cls :: attrs) [ Fur.text m ] ] | None -> [] in
  Fur.frag (line "flash" [] form.flash @ line "flash alert" [ Fur.attr "role" "alert" ] form.alert)

(* a field that somebody has cleared stays cleared, so what is stored counts only before anything was sent *)
let value ?initial form name =
  match (form.sent, initial) with
  | Some sent, _ -> Option.value ~default:"" (List.assoc_opt name sent)
  | None, Some text -> text
  | None, None -> Option.value ~default:"" (List.assoc_opt name form.stored)

(* a box without its tick sends nothing *)
let checked ?initial form name =
  match (form.sent, initial) with
  | Some sent, _ -> ( match List.assoc_opt name sent with Some v -> v <> "" | None -> false)
  | None, Some ticked -> ticked
  | None, None -> List.mem_assoc name form.stored

let values form name = List.filter_map (fun (k, v) -> if k = name then Some v else None) (Option.value form.sent ~default:form.stored)

(* the fields that this render had a place for, so that no error is lost: see [unshown] *)
let placed : string list ref Fur.Per_render.key = Fur.Per_render.key ()

let error form name =
  let names = Fur.Per_render.get_or placed (fun () -> ref []) in
  names := name :: !names;
  match List.filter_map (fun (e : Sift.error) -> match e.path with x :: _ when x = name -> Some e.msg | [] when name = "" -> Some e.msg | _ -> None) form.errors with
  | [] -> Fur.frag []
  | told -> Fur.h "ul" (Fur.attr "class" "errors" :: (if name = "" then [ Fur.attr "role" "alert" ] else [])) (List.map (fun m -> Fur.h "li" [] [ Fur.text m ]) told)

let unshown form =
  let names = match Fur.Per_render.get placed with Some names -> !names | None -> [] in
  List.filter (fun (e : Sift.error) -> not (List.mem (match e.path with x :: _ -> x | [] -> "") names)) form.errors

let%test "a form shows what is stored, and then exactly what was sent" =
  let codec = Sift.(record Fun.id |> field (req "name" string) Fun.id |> seal) in
  let stored = prefill (ctx ()) codec "Den" and sent = prefill (ctx ~sent:[ ("name", ""); ("tag", "a"); ("tag", "b") ] ()) codec "Den" in
  value stored "name" = "Den" && value sent "name" = "" && values sent "tag" = [ "a"; "b" ] && checked stored "name" && not (checked sent "name")
  && posted sent && not (posted stored)

let%test "a message and an error are there when there is one, and else nothing" =
  let html = Fur.to_html in
  html (flash (ctx ~flash:"saved!" ())) = {|<p class="flash">saved!</p>|}
  && html (flash (ctx ~alert:"Not possible" ())) = {|<p class="flash alert" role="alert">Not possible</p>|}
  && html (flash (ctx ())) = ""
  && html (error (ctx ~errors:[ Sift.err [ "name" ] "is empty" ] ()) "name") = {|<ul class="errors"><li>is empty</li></ul>|}
  && html (error (ctx ()) "name") = ""
  && html (error (ctx ~errors:[ Sift.err [] "nobody of that name" ] ()) "") = {|<ul class="errors" role="alert"><li>nobody of that name</li></ul>|}
