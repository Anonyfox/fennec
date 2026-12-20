(* Pulse.Random — Meteor's [Random]: [id] mints unmistakable-alphabet ids (both sides), the server's
   [secret] draws unguessable URL-safe tokens from the OS CSPRNG; [Stdlib.Random] stays reachable
   through it, so [open Pulse] never breaks [Random.int]. *)

module Pulse = Fennec_pulse_app

let check msg c = if c then Printf.printf "  ok: %s\n%!" msg else (Printf.printf "  FAIL: %s\n%!" msg; exit 1)
let all_in alphabet s = String.for_all (fun c -> String.contains alphabet c) s

let () =
  let id = Pulse.Random.id () in
  check "id is 17 characters by default" (String.length id = 17);
  check "id avoids look-alike glyphs" (all_in "23456789ABCDEFGHJKLMNPQRSTWXYZabcdefghijkmnopqrstuvwxyz" id);
  check "id ~n sets the length" (String.length (Pulse.Random.id ~n:8 ()) = 8);
  let ids = List.init 1000 (fun _ -> Pulse.Random.id ()) in
  check "1000 ids are distinct" (List.length (List.sort_uniq compare ids) = 1000);
  let s = Pulse.Random.secret () in
  check "secret is 43 characters (256 bits) by default" (String.length s = 43);
  check "secret is URL-safe" (all_in "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_" s);
  check "secret ~n sets the length" (String.length (Pulse.Random.secret ~n:64 ()) = 64);
  check "two secrets differ" (Pulse.Random.secret () <> Pulse.Random.secret ());
  check "Stdlib.Random is still reachable through it" (let n = Pulse.Random.int 10 in n >= 0 && n < 10);
  print_endline "Pulse.Random: all checks passed"
