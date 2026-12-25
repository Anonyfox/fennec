(* How many times the SSR driver renders a page. A page that asks for no data is rendered ONCE (it was
   rendered twice — a data pass whose HTML was thrown away, then the page — doubling every request's
   cost). A page that asks for data renders once more per round of fetching, and the last pass, the one
   that asks for nothing new, is the page that is served. *)

let () =
  let setups = ref 0 in
  let counted label () = Fur.comp ~cid:"counted" (fun () -> incr setups; fun () -> Fur.text label) in
  let router =
    Fur.Router.make ()
    |> Fur.Router.page "/" (fun () () -> counted "the book" ())
    |> Fur.Router.page "/fox" (fun () () ->
           let name = Fur.Data.string "fox-name" ~fallback:"…" () in
           Fur.h "b" [] [ counted "fox: " (); Fur.text (Fur.Data.value name) ])
  in
  let mount =
    { Fur.Mount.base = ""; root = (fun () () -> Fur.h "main" [] [ Fur.outlet () ]); router;
      document = (fun (ctx : Fur.Doc.ctx) -> Fur.raw ctx.body); app = "book"; static = false }
  in
  let source = function "fox-name" -> Some "Vixen" | _ -> None in
  let handle = Fur_ssr.handler ~source ~mounts:[ mount ] in
  let answer path = match (Option.get (handle path)) () with `Html (status, body) -> (body, status) | _ -> failwith "no page" in
  let contains s sub =
    let n = String.length s and m = String.length sub in
    let rec go i = i + m <= n && (String.sub s i m = sub || go (i + 1)) in
    go 0
  in
  let body, status = answer "/" in
  if not (status = 200 && contains body "the book") then failwith ("the page did not render: " ^ body);
  if !setups <> 1 then failwith (Printf.sprintf "a page with no data rendered %d times, not once" !setups);
  setups := 0;
  let body, _ = answer "/fox" in
  if not (contains body "Vixen") then failwith ("the served page is not the one with its data: " ^ body);
  if !setups <> 2 then failwith (Printf.sprintf "a page with one round of data rendered %d times, not twice" !setups);
  print_endline "test_render_passes: a page with no data renders once, a page with data once per round — OK"
