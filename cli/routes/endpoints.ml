open Parsetree

type t = { name : string; hosts : string list; also : (string * string) list; moved : (string * string) list; apps : string list; computed : string list }

let text e = match e.pexp_desc with Pexp_constant { pconst_desc = Pconst_string (text, _, _); _ } -> Some text | _ -> None
let pair e = match e.pexp_desc with Pexp_tuple [ (None, a); (None, b) ] -> ( match (text a, text b) with Some a, Some b -> Some (a, b) | _ -> None) | _ -> None

let app e =
  match e.pexp_desc with
  | Pexp_ident { txt = Ldot ({ txt = Lident "Routes"; _ }, { txt = app; _ }); _ } -> Some app
  | _ -> None

(* [None] where one of them is not written out *)
let rec list_of read e =
  match e.pexp_desc with
  | Pexp_construct ({ txt = Lident "[]"; _ }, None) -> Some []
  | Pexp_construct ({ txt = Lident "::"; _ }, Some { pexp_desc = Pexp_tuple [ (None, one); (None, rest) ]; _ }) -> (
    match (read one, list_of read rest) with Some one, Some rest -> Some (one :: rest) | _ -> None)
  | _ -> None

let is_endpoint e = match e.pexp_desc with Pexp_ident { txt = Lident "endpoint" | Ldot (_, { txt = "endpoint"; _ }); _ } -> true | _ -> false

let of_call arguments =
  let plain = List.filter_map (function Asttypes.Nolabel, e -> Some e | _ -> None) arguments in
  match (List.find_map text plain, List.find_map (fun e -> match list_of app e with Some (_ :: _ as apps) -> Some apps | _ -> None) plain) with
  | Some name, Some apps ->
    let computed = ref [] in
    let listed label read =
      match List.find_map (function Asttypes.Labelled is, e when is = label -> Some e | _ -> None) arguments with
      | None -> []
      | Some e -> ( match list_of read e with Some them -> them | None -> computed := label :: !computed; [])
    in
    let hosts = listed "hosts" text in
    let also = listed "also" pair in
    let moved = listed "moved" pair in
    Some { name; hosts; also; moved; apps; computed = List.rev !computed }
  | _ -> None

let is_serve e = match e.pexp_desc with Pexp_ident { txt = Lident "serve" | Ldot (_, { txt = "serve"; _ }); _ } -> true | _ -> false

(* as [serve] has them, which is what their ports go by. One that is only made somewhere comes last *)
let in_order ~served found =
  let place endpoint = Option.value (List.find_index (List.memq endpoint) served) ~default:max_int in
  List.stable_sort (fun one other -> compare (place one) (place other)) found

let read source =
  let found = ref [] and named = ref [] and served = ref [] in
  let within e visit = let before = !found in visit e; List.filter (fun one -> not (List.memq one before)) !found in
  let expr (self : Ast_iterator.iterator) e =
    match e.pexp_desc with
    | Pexp_apply (called, arguments) when is_endpoint called ->
      Option.iter (fun endpoint -> found := endpoint :: !found) (of_call arguments);
      Ast_iterator.default_iterator.expr self e
    | Pexp_apply (called, arguments) when is_serve called ->
      let one e = match e.pexp_desc with Pexp_ident { txt = Lident name; _ } -> Some (Option.value (List.assoc_opt name !named) ~default:[]) | _ -> Some (within e (self.expr self)) in
      List.iter (function Asttypes.Nolabel, e when list_of (fun _ -> Some ()) e <> None -> Option.iter (fun them -> served := them) (list_of one e) | _, e -> self.expr self e) arguments
    | _ -> Ast_iterator.default_iterator.expr self e
  in
  let value_binding (self : Ast_iterator.iterator) vb =
    match vb.pvb_pat.ppat_desc with
    | Ppat_var { txt; _ } -> let made = within vb.pvb_expr (self.expr self) in named := (txt, made) :: !named
    | _ -> Ast_iterator.default_iterator.value_binding self vb
  in
  match Parse.implementation (Lexing.from_string source) with
  | tree ->
    let visit = { Ast_iterator.default_iterator with expr; value_binding } in
    visit.structure visit tree;
    in_order ~served:!served (List.rev !found)
  | exception (Syntaxerr.Error _ | Lexer.Error _) -> []

let%test "they are read as they are written, with what stands behind them" =
  let source =
    {|(* Fennec.endpoint "old" [ Routes.old ] *)
let web = Fennec.endpoint "web" ~also:[ ("/new", "/:id/edit") ] ~moved:[ ("/a/:id", "/b/:id") ] [ Routes.shop; Routes.docs ]
let () = Fennec.(serve [ web; endpoint "admin" ~hosts [ Routes.desk ] |> Paw.use guard ])|}
  in
  let one = { name = "web"; hosts = []; also = [ ("/new", "/:id/edit") ]; moved = [ ("/a/:id", "/b/:id") ]; apps = [ "shop"; "docs" ]; computed = [] } in
  read source = [ one; { one with name = "admin"; also = []; moved = []; apps = [ "desk" ]; computed = [ "hosts" ] } ] && read "let x = (" = []

let%test "their order is that of serve" =
  let names source = List.map (fun endpoint -> endpoint.name) (read source) in
  let made = {|let admin = endpoint "admin" [ Routes.desk ] let web = endpoint "web" [ Routes.shop ] |} in
  names (made ^ "let () = serve [ web; admin ]") = [ "web"; "admin" ]
  && names (made ^ {|let () = serve [ endpoint "api" [ Routes.api ]; web; admin ]|}) = [ "api"; "web"; "admin" ]
  && names (made ^ "let () = serve all") = [ "admin"; "web" ]

let addresses ~port endpoints =
  let at i = Printf.sprintf "http://localhost:%d" (port + 1 + i) in
  let variable name = "FENNEC_URL_" ^ String.map (function '-' -> '_' | letter -> Char.uppercase_ascii letter) name in
  (* the first one is also meant where none is named *)
  (if endpoints = [] then [] else [ ("FENNEC_URL", at 0) ]) @ List.mapi (fun i { name; _ } -> (variable name, at i)) endpoints

let%test "each has the port behind the one before" =
  addresses ~port:4000 (read {|let () = serve [ endpoint "web" [ Routes.shop ]; endpoint "back-room" [ Routes.desk ] ]|})
  = [ ("FENNEC_URL", "http://localhost:4001"); ("FENNEC_URL_WEB", "http://localhost:4001"); ("FENNEC_URL_BACK_ROOM", "http://localhost:4002") ]
