(* THE oversell race: the Ember Stove has ONE left and N buyers check it out at the same instant, each on
   its own domain (Paw serves requests across domains, so this is what a real rush looks like). Exactly
   one order may exist afterwards, the shelf must read 0, and every other buyer must get Sold_out — never
   a second order for a stove that isn't there. Runs on burrow (the embedded engine `fennec dev` and a
   single-box deploy use) in a fresh temp dir. *)

let dir = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "fsc-oversell-%d" (Unix.getpid ()))

(* burrow by default; [FSC_OVERSELL_URL=:memory:] runs the same race on the in-memory backend *)
let () = Unix.putenv "MONGO_URL" (Option.value (Sys.getenv_opt "FSC_OVERSELL_URL") ~default:("burrow://" ^ dir))

module Pulse = Fennec_pulse_app

let check msg c = if c then Printf.printf "  ok: %s\n%!" msg else (Printf.printf "  FAIL: %s\n%!" msg; exit 1)

let buyers = 8

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  (* the data layer's boot, as Fennec.serve runs it: the ambient switch, then every declared collection
     opened (a collection can't be created inside a workflow's transaction on burrow) *)
  Pulse.install ();
  Fennec_mongo_dynamic.boot ~sw ~net:(Eio.Stdenv.net env) ();
  ignore
    (Product.create
       { Product.id = ""; slug = "ember-stove"; name = "Ember Stove"; tagline = ""; description = ""; price = 12_900;
         category = Fire; stock = 1; featured = false });
  let buyer i =
    { Placement.email = Printf.sprintf "fox%d@dunes.example" i; name = "Fox"; address = "1 Dune"; city = "X";
      postcode = "1"; country = "Y"; user = "" }
  in
  let won = Atomic.make 0 and sold_out = Atomic.make 0 and other = Atomic.make 0 in
  let dm = Eio.Stdenv.domain_mgr env in
  let gate = Atomic.make false in
  Eio.Fiber.all
    (List.init buyers (fun i () ->
         Eio.Domain_manager.run dm (fun () ->
             while not (Atomic.get gate) do Domain.cpu_relax () done;
             match Placement.place_order (buyer i, [ { Pack.slug = "ember-stove"; qty = 1 } ]) with
             | _ -> Atomic.incr won
             | exception Placement.Sold_out _ -> Atomic.incr sold_out
             | exception e -> Printf.printf "  unexpected: %s\n%!" (Printexc.to_string e); Atomic.incr other))
     @ [ (fun () -> Atomic.set gate true) ]);
  let orders = Order.all () in
  let stock = match Product.find_one Product.([%q slug = "ember-stove"]) with Some p -> p.stock | None -> -1 in
  Printf.printf "  %d buyers: %d won, %d sold out, %d other; %d orders; stock %d\n%!" buyers (Atomic.get won)
    (Atomic.get sold_out) (Atomic.get other) (List.length orders) stock;
  check "exactly one buyer got the stove" (Atomic.get won = 1);
  check "every other buyer was told it's sold out" (Atomic.get sold_out = buyers - 1);
  check "exactly one order exists" (List.length orders = 1);
  check "the shelf reads 0, never negative" (stock = 0);
  ignore (Sys.command ("rm -rf " ^ Filename.quote dir));
  Printf.printf "oversell race: one stove, one order\n%!"
