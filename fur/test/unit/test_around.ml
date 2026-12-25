open Fur

let%test "csrf_field: empty without a provider; with one, the token rides the field AND the render's seed" =
  let empty = to_html (csrf_field ()) = "" in
  Data.clear_seed ();
  Csrf.set_provider (fun () -> Some "tok-1");
  let html = to_html (csrf_field ()) in
  let seeded = Hashtbl.find_opt (Data.seed_table ()) Csrf.seed_key = Some "tok-1" in
  Csrf.set_provider (fun () -> None);
  Data.clear_seed ();
  empty && html = {|<input type="hidden" name="_csrf_token" value="tok-1"/>|} && seeded

(* the scroll primitives are browser-only: on the server they are inert, so a component that reads the
   scroll position in a handler or jumps a feed still renders (SSR never dispatches events) *)
let%test "target_number / Browser.scroll_to are inert on the server" =
  Browser.scroll_to ".feed" 0.;
  target_number "scrollTop" = 0.

let%test "flash: the server takes it once per render (seeding it), and a render without one shows none" =
  Data.clear_seed ();
  let pending = ref [ ("flash", "Saved"); ("alert", "Not possible") ] in
  Flash.set_provider (fun k -> let m = List.assoc_opt k !pending in pending := List.remove_assoc k !pending; m);
  let first = flash () and again = flash () and wrong = alert () in
  let seeded = Hashtbl.find_opt (Data.seed_table ()) Flash.seed_key = Some "Saved" in
  Data.clear_seed ();
  let next_page = flash () and no_alert = alert () in
  Flash.set_provider (fun _ -> None);
  first = Some "Saved" && again = Some "Saved" && wrong = Some "Not possible" && seeded && next_page = None
  && no_alert = None

let%test "on_key / Browser.focus are inert on the server: no shortcut ever fires during SSR" =
  let fired = ref false in
  Browser.focus "[data-search]";
  on_key (fun _ -> fired := true);
  not !fired

let%test "now is the wall clock (seconds since the epoch, sub-second)" =
  let t = now () in
  t > 1.7e9 && t < 4e9 && Float.rem t 1. <> 0. || now () <> t
