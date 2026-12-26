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

let read source =
  let found = ref [] in
  let expr (self : Ast_iterator.iterator) e =
    (match e.pexp_desc with Pexp_apply (called, arguments) when is_endpoint called -> Option.iter (fun endpoint -> found := endpoint :: !found) (of_call arguments) | _ -> ());
    Ast_iterator.default_iterator.expr self e
  in
  match Parse.implementation (Lexing.from_string source) with
  | tree ->
    let visit = { Ast_iterator.default_iterator with expr } in
    visit.structure visit tree;
    List.rev !found
  | exception (Syntaxerr.Error _ | Lexer.Error _) -> []

let%test "they are read as they are written, with what stands behind them" =
  let source =
    {|(* Fennec.endpoint "old" [ Routes.old ] *)
let web = Fennec.endpoint "web" ~also:[ ("/new", "/:id/edit") ] ~moved:[ ("/a/:id", "/b/:id") ] [ Routes.shop; Routes.docs ]
let () = Fennec.(serve [ web; endpoint "admin" ~hosts [ Routes.desk ] |> Paw.use guard ])|}
  in
  let one = { name = "web"; hosts = []; also = [ ("/new", "/:id/edit") ]; moved = [ ("/a/:id", "/b/:id") ]; apps = [ "shop"; "docs" ]; computed = [] } in
  read source = [ one; { one with name = "admin"; also = []; moved = []; apps = [ "desk" ]; computed = [ "hosts" ] } ] && read "let x = (" = []
