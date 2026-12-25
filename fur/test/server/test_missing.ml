(* A page whose record isn't there raises [Fur.Missing] — from its own code or from a workflow it calls.
   The SSR driver answers with the app's not-found page in its place and a real 404: never a 500, and
   never a blank outlet. *)

let () =
  Eio_main.run @@ fun _ ->
  let router =
    Fur.Router.make ~not_found:(fun () () -> Fur.text "no such den") ()
    |> Fur.Router.page "/" (fun () () -> Fur.text "the book")
    |> Fur.Router.page "/dens/:id" (fun () () ->
           match Fur.Router.param "id" with Some "thorns" -> Fur.text "Den of Thorns" | _ -> raise Fur.Missing)
  in
  let mount =
    { Fur.Mount.base = ""; root = (fun () () -> Fur.h "main" [] [ Fur.outlet () ]); router;
      document = (fun (ctx : Fur.Doc.ctx) -> Fur.raw ctx.body); app = "book"; static = false }
  in
  let handle = Fur_ssr.handler ~mounts:[ mount ] in
  let answer path = match (Option.get (handle path)) () with `Html (status, body) -> (body, status) | _ -> failwith "no page" in
  let contains s sub =
    let n = String.length s and m = String.length sub in
    let rec go i = i + m <= n && (String.sub s i m = sub || go (i + 1)) in
    go 0
  in
  let body, status = answer "/dens/thorns" in
  assert (status = 200 && contains body "Den of Thorns");
  let body, status = answer "/dens/cellar" in
  assert (status = 404 && contains body "no such den" && not (contains body "Den of"));
  (* the next request on the same app is its own render: found again *)
  let _, status = answer "/" in
  assert (status = 200);
  print_endline "test_missing: OK"
