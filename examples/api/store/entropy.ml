(* Secure randomness for minted secrets (API keys, generated slugs) — /dev/urandom, FAIL CLOSED:
   if the system source is unavailable we refuse to mint rather than fall back to something
   guessable (the same posture as Fennec.Accounts' internal secrets). *)

let urandom (n : int) : string =
  match open_in_bin "/dev/urandom" with
  | ic ->
    Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () -> really_input_string ic n)
  | exception Sys_error msg -> failwith ("trails: secure randomness unavailable (/dev/urandom): " ^ msg)

(* lowercase hex — the alphabet every minted identifier uses (URL-safe, greppable, case-stable) *)
let hex (s : string) : string =
  let b = Buffer.create (String.length s * 2) in
  String.iter (fun c -> Buffer.add_string b (Printf.sprintf "%02x" (Char.code c))) s;
  Buffer.contents b

(* ──── tests ──── *)

let%test "hex encodes each byte as two lowercase digits" = hex "\x00\xff\x0a" = "00ff0a"
let%test "urandom returns exactly n bytes" = String.length (urandom 20) = 20
let%test "two draws differ (sanity, 160 bits)" = urandom 20 <> urandom 20
