open Fur

let%test_unit "seeded resource is ready value" =
  Data.clear_seed ();
  Data.put_seed "k" "v";
  let hit = Data.string "k" ~fallback:"f" () in
  Hunt_unit.check_eq "seeded resource is ready value"
    ~expected:"v" ~got:(Data.value hit)

let%test_unit "seeded not loading" =
  Data.clear_seed ();
  Data.put_seed "k" "v";
  let hit = Data.string "k" ~fallback:"f" () in
  Hunt_unit.check "seeded not loading" (not (Data.loading hit))

let%test_unit "miss shows fallback" =
  Data.clear_seed ();
  Data.set_source (fun _ _ -> ());
  let miss = Data.string "absent" ~fallback:"f" () in
  Hunt_unit.check_eq "miss shows fallback"
    ~expected:"f" ~got:(Data.value miss)

let%test_unit "miss is loading" =
  Data.clear_seed ();
  Data.set_source (fun _ _ -> ());
  let miss = Data.string "absent" ~fallback:"f" () in
  Hunt_unit.check "miss is loading" (Data.loading miss)

(* a typed value, with the JSON of a page by hand: Fur has no library for it *)
type card = { who : string; count : int }

let card_json =
  { Json.write = (fun c -> Printf.sprintf {|{"who":%S,"count":%d}|} c.who c.count);
    read =
      (fun text ->
        match Scanf.sscanf text {|{"who":%S,"count":%d}|} (fun who count -> { who; count }) with
        | c when c.count >= 0 -> Ok c
        | _ -> Error "a count below 0"
        | exception _ -> Error "no card") }

let no_card = { who = "?"; count = 0 }

let%test "a typed value comes back as it was written" =
  Data.with_context @@ fun () ->
  Data.put_seed "/api/demo" (card_json.write { who = "Ada"; count = 7 });
  let r = Data.model card_json "/api/demo" ~fallback:no_card () in
  Data.value r = { who = "Ada"; count = 7 } && not (Data.loading r)

let%test "what cannot be read is as if it had never come" =
  List.for_all
    (fun text ->
      Data.with_context @@ fun () ->
      Data.put_seed "/api/demo" text;
      Data.value (Data.model card_json "/api/demo" ~fallback:no_card ()) = no_card)
    [ {|{"who":"Ada","count":-1}|}; "<html>"; "" ]

let%test_unit "what a component has come by belongs to its render, and nobody else gets at it" =
  let render who =
    let text = Data.local "who" ~fallback:"…" (Data.Server_only.fn (fun () -> who)) in
    let card = Data.model_local card_json "a card" ~fallback:no_card (Data.Server_only.fn (fun () -> { who; count = 7 })) in
    (text, card)
  in
  let key name = Option.get (snd (Data.asked ("/?fur-data=" ^ Url.encode name))) in
  Data.with_context (fun () ->
      let text, card = render "Ada" in
      Hunt_unit.check "the fallback at first" (Data.value text = "…" && Data.value card = no_card);
      Data.with_context (fun () ->
          ignore (render "Bob");
          Hunt_unit.check "each has their own" (Data.fetch (key "who") = Some (`Text "Bob")));
      Hunt_unit.check "also afterwards" (Data.fetch (key "who") = Some (`Text "Ada"));
      Hunt_unit.check "one that nobody has" (Data.fetch (key "whose") = None);
      Hunt_unit.check "a model is JSON" (match Data.fetch (key "a card") with Some (`Json _) -> true | _ -> false);
      let text, card = render "Eve" in
      Hunt_unit.check "it is fetched once for a page" (Data.value text = "Ada" && Data.value card = { who = "Ada"; count = 7 }));
  ignore (render "Mallory");
  Hunt_unit.check "nothing is left, and nothing is kept outside of a render" (Data.fetch (key "who") = None)

let%test "a page that is asked for one of its values: which one, and the address it has without that" =
  Data.asked "/foxes?page=2&fur-data=a%20card&sort=age" = ("/foxes?page=2&sort=age", Some (Data.local_key "a card"))
  && Data.asked "/foxes?fur-data=who" = ("/foxes", Some (Data.local_key "who"))
  && Data.asked "/?fur-data=%7E%77ho&fur-data=whose" = ("/", Some (Data.local_key "~who"))
  && Data.asked "/foxes?q=what?&x=fur-data=who" = ("/foxes?q=what?&x=fur-data=who", None)
  && Data.asked "/foxes" = ("/foxes", None)

let%test_unit "to_script assigns global" =
  Data.clear_seed (); Data.put_seed "u" "ok";
  let s = Data.to_script () in
  Hunt_unit.check "to_script assigns global"
    (Hunt_unit.contains s "window.__FUR_DATA__={")

let%test_unit "to_script contains pair" =
  Data.clear_seed (); Data.put_seed "u" "ok";
  let s = Data.to_script () in
  Hunt_unit.check "to_script contains pair"
    (Hunt_unit.contains s "\"u\":\"ok\"")

let%test "to_script: a value cannot end the <script>, nor its own string" =
  Data.clear_seed (); Data.put_seed "u" "</script>\n\"é\\\r";
  Data.to_script () = {|window.__FUR_DATA__={"u":"\u003c/script>\n\"é\\\r"}|}

let%test "Per_render: each render has its own value — one request never sees another's" =
  let k : int ref Per_render.key = Per_render.key () in
  let a = Data.with_context (fun () -> let r = Per_render.get_or k (fun () -> ref 0) in incr r; incr r; !(Per_render.get_or k (fun () -> ref 100))) in
  let b = Data.with_context (fun () -> Per_render.get k) in
  a = 2 && b = None

let%test "a render's context is its own: nothing it seeds or sets outlives it, and a nested one restores the outer" =
  let k : string Per_render.key = Per_render.key () in
  Data.with_context (fun () ->
      Per_render.set k "outer";
      Data.put_seed "page" "1";
      let inner = Data.with_context (fun () -> Per_render.set k "inner"; Data.put_seed "page" "2"; Per_render.get k) in
      inner = Some "inner" && Per_render.get k = Some "outer" && Hashtbl.find_opt (Data.seed_table ()) "page" = Some "1")
  && Data.with_context (fun () -> Per_render.get k = None)

(* the per-request leak: a server render's [watch]/[memo] used to file its disposer in the process-wide
   root scope, where nothing ever ran it — so a long-lived signal it read kept one more subscriber, and
   the process one more closure, per request, forever *)
let%test "a server render's cleanups run when its context ends: a long-lived signal keeps no subscriber from it" =
  let global = signal 1 in
  let cleaned = ref 0 in
  let render () =
    Data.with_context (fun () ->
        let doubled = memo (fun () -> get global * 2) in
        let (_stop : unit -> unit) = watch (fun () -> ignore (get doubled)) in
        on_cleanup (fun () -> incr cleaned);
        to_html (h "b" [] [ Text (string_of_int (peek doubled)) ]))
  in
  let pages = List.init 50 (fun _ -> render ()) in
  List.for_all (( = ) "<b>2</b>") pages && !cleaned = 50 && Atomic.get global.subs = []

let%test "a render's cleanups run even when it raises, and one failing cleanup never skips the rest" =
  let ran = ref [] in
  (try
     Data.with_context (fun () ->
         on_cleanup (fun () -> ran := "first" :: !ran);
         on_cleanup (fun () -> failwith "boom");
         on_cleanup (fun () -> ran := "last" :: !ran);
         failwith "render failed")
   with Failure _ -> ());
  List.rev !ran = [ "last"; "first" ]
