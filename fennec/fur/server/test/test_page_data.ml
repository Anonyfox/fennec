(* The data of a component ({!Fur.Data.local}) is asked of its page: whoever guards the page guards it, each visitor gets
   their own, and nothing of it is there for somebody else. *)

module Conn = Paw.Conn
module Data = Fur.Data
module Url = Fur.Url

type den = { fox : string; cubs : int }

let den = Sift.(seal (record (fun fox cubs -> { fox; cubs }) |> field (req "fox" string) (fun d -> d.fox) |> field (req "cubs" int) (fun d -> d.cubs)))

let visitor () = Option.value (Option.bind (Conn.current ()) (fun c -> Conn.cookie c "fox")) ~default:"nobody"
let pause = ref ignore and fetched = ref 0

(* each fetcher closes over the props of its component, and asks who is there *)
let secret_of ~id () =
  let secret = Data.local "secret" ~fallback:"…" (Data.Server_only.fn (fun () -> !pause (); incr fetched; Printf.sprintf "%s of %s" id (visitor ()))) in
  Fur.text (Data.value secret)

let foxes () =
  let found = Data.local "found" ~fallback:"…" (Data.Server_only.fn (fun () -> Fur.Url.query (Fur.query_params ()))) in
  Fur.text (Data.value found)

let den_of ~id () =
  let it = Data.model_local den "a den" ~fallback:{ fox = "…"; cubs = 0 } (Data.Server_only.fn (fun () -> { fox = id; cubs = String.length id })) in
  Fur.text (Data.value it).fox

(* its second value is only asked for when the first one is there *)
let two_steps () =
  let first = Data.local "first" ~fallback:"" (Data.Server_only.fn (fun () -> "one")) in
  match Data.value first with
  | "" -> Fur.text "…"
  | first -> Fur.text (Data.value (Data.local "second" ~fallback:"…" (Data.Server_only.fn (fun () -> first ^ " and two"))))

(* the page finds out that there is nothing for this visitor after a part of it has been fetched *)
let private_den () =
  let owner = Data.local "owner" ~fallback:"" (Data.Server_only.fn (fun () -> "Vixen")) in
  match Data.value owner with "" -> Fur.text "…" | owner when owner = visitor () -> Fur.text owner | _ -> raise Fur.Missing

let page =
  let of_id component () () = component ~id:(Option.get (Fur.param "id")) () in
  let router =
    Fur.Router.make ~not_found:(fun () () -> Fur.text "no such den") ()
    |> Fur.Router.page "/" (fun () () -> Fur.text "the book")
    |> Fur.Router.page "/foxes" (fun () () -> foxes ())
    |> Fur.Router.page "/secrets/:id" (of_id secret_of)
    |> Fur.Router.page "/dens/:id" (of_id den_of)
    |> Fur.Router.page "/steps" (fun () () -> two_steps ())
    |> Fur.Router.page "/private" (fun () () -> private_den ())
  in
  let note = ref (Some "Saved") in
  Fur.Flash.set_provider (fun _ -> let said = !note in note := None; said);
  Fur_ssr.handler
    ~mounts:
      [ { Fur.base = ""; router; app = "book"; static = false; document = (fun (ctx : Fur.Doc.ctx) -> Fur.raw ("<html>" ^ ctx.data ^ ctx.body));
          root = (fun () () -> Fur.h "main" [] [ Fur.text (if Fur.pathname () = "/private" then Option.value (Fur.flash ()) ~default:"" else ""); Fur.outlet () ]) } ]

let endpoint =
  let password = Paw.Basic_auth.make ~username:"vixen" ~password:"den" () in
  Paw.Endpoint.(make ~name:"book" () |> app page |> use_matched (fun c -> if Conn.path c = "/dens/closed" then password c else c) |> handler)

let ask ?(headers = []) ?(fox = "Ada") path query_string =
  let headers = ("cookie", "fox=" ^ fox) :: headers in
  match Conn.resp (endpoint (Conn.make (Paw.Http.make_request ~meth:Paw.Http.GET ~path ~query_string ~headers ()))) with
  | Some { status; headers; body } -> (status, List.assoc_opt "content-type" headers, List.assoc_opt "cache-control" headers, body)
  | None -> Hunt_unit.fail ("nobody answers " ^ path)

let value ?headers ?fox path name = ask ?headers ?fox path ("fennec-data=" ^ Url.encode name)
let text body = (200, Some "text/plain; charset=utf-8", Some "no-store", body)
let contains = Hunt_unit.contains

let%test "a page has the value on its first paint, and gives it alone when the browser asks for it" =
  let status, _, _, body = ask "/secrets/a" "" in
  status = 200 && contains body "a of Ada"
  && value "/secrets/a" "secret" = text "a of Ada"
  && value "/dens/red" "a den" = (200, Some "application/json", Some "no-store", {|{"fox":"red","cubs":3}|})
  && value "/steps" "second" = text "one and two"
  && (fetched := 0; ignore (value "/secrets/a" "secret"); !fetched = 1)

let%test "behind a password there is no data without it" =
  let password = [ ("authorization", "Basic " ^ Base64.encode_string "vixen:den") ] in
  let status, _, _, body = value "/dens/closed" "a den" in
  let let_in, _, _, there = value ~headers:password "/dens/closed" "a den" in
  status = 401 && (not (contains body "cubs")) && let_in = 200 && contains there {|"cubs":6|}

let%test "each visitor and each page has their own, whoever came before" =
  value ~fox:"Ada" "/secrets/a" "secret" = text "a of Ada"
  && value ~fox:"Bob" "/secrets/b" "secret" = text "b of Bob"
  && value ~fox:"Ada" "/secrets/a" "secret" = text "a of Ada"

let%test "two at the same moment get their own" =
  Eio_main.run @@ fun _ ->
  pause := Eio.Fiber.yield;
  let all = Eio.Fiber.List.map (fun n -> value ~fox:(string_of_int n) ("/secrets/" ^ string_of_int n) "secret") (List.init 20 Fun.id) in
  pause := ignore;
  all = List.init 20 (fun n -> text (Printf.sprintf "%d of %d" n n))

let%test "what a page has not is not there, and no page comes instead of it" =
  let nothing path name = match value path name with 404, Some "text/plain; charset=utf-8", Some "no-store", body -> not (contains body "<html>") | _ -> false in
  nothing "/" "secret" && nothing "/secrets/a" "whose" && nothing "/nowhere" "secret" && nothing "/api/secret" "secret"

let%test "the page has its own query, and does not hear of the question" =
  ask "/foxes" "q=red&fennec-data=found&page=2" = text "q=red&page=2" && ask "/foxes" "fennec-data=found" = text ""

let%test "a page that is not for this visitor gives nothing that it had fetched until then" =
  let status, _, _, body = ask ~fox:"Ada" "/private" "" in
  let refused, _, _, _ = value ~fox:"Ada" "/private" "owner" in
  status = 404 && contains body "no such den" && (not (contains body "Vixen")) && contains body "Saved" && refused = 404
  && value ~fox:"Vixen" "/private" "owner" = text "Vixen"

let () = exit (Hunt_unit.run ())
