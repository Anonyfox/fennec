(* The app's ONE signing secret, from the environment, with no silent fallback where it matters.

   [FENNEC_SECRET] (legacy name [FENNEC_ACCOUNTS_SECRET], still honoured) is the base every signed thing
   derives from: sessions, CSRF tokens, the accounts login cookie. Production REQUIRES it — a random
   per-process fallback there means every deploy logs everyone out and every replica rejects the
   others' cookies, a failure that surfaces far from its cause. Dev (bytecode, or
   FENNEC_ENV=development) may run without one: an ephemeral secret, stable for the process (so every
   paw in it agrees); `fennec dev` exports a stable per-project one so a restart keeps you logged in.

   Paws use [derive purpose] — an HMAC of the base — so the session key, the CSRF key and the accounts
   key are distinct, and one leaking (say, through a logged token) reveals nothing about the others. *)

let env = "FENNEC_SECRET"
let legacy_env = "FENNEC_ACCOUNTS_SECRET"
let min_bytes = 16

let ephemeral () =
  let ic = open_in_bin "/dev/urandom" in
  Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () -> "fennec-ephemeral-" ^ Base64.encode_string (really_input_string ic 24))

(* pure, for tests: the variable's value (if any), whether we are in dev, and an ephemeral minter *)
let resolve ~value ~dev ~mint =
  match value with
  | Some s when String.length s >= min_bytes -> s
  | Some _ -> invalid_arg (Printf.sprintf "%s must be at least %d bytes" env min_bytes)
  | None when dev -> mint ()
  | None ->
    invalid_arg
      (Printf.sprintf
         "%s is required in production (at least %d bytes, the same on every replica; e.g. `openssl rand \
          -base64 32`). Without it every deploy would log all users out."
         env min_bytes)

let lookup () =
  match Sys.getenv_opt env with
  | Some _ as v -> v
  | None -> Sys.getenv_opt legacy_env

let base =
  let memo = lazy (resolve ~value:(lookup ()) ~dev:(Dev_proto.is_dev ()) ~mint:ephemeral) in
  fun () -> Lazy.force memo

let derive purpose = Digestif.SHA256.(to_raw_string (hmac_string ~key:(base ()) ("fennec\000" ^ purpose)))

let%test "a set secret is used; a short one is refused" =
  resolve ~value:(Some "0123456789abcdef") ~dev:false ~mint:(fun () -> assert false) = "0123456789abcdef"
  && (try ignore (resolve ~value:(Some "short") ~dev:true ~mint:ephemeral); false with Invalid_argument _ -> true)

let%test "dev without one mints; production without one refuses, naming the variable" =
  resolve ~value:None ~dev:true ~mint:(fun () -> "minted-secret-xyz") = "minted-secret-xyz"
  && (try ignore (resolve ~value:None ~dev:false ~mint:ephemeral); false
      with Invalid_argument m -> Fennec_hunt_unit.str_contains m "FENNEC_SECRET is required in production")

let%test "derived keys are per purpose, stable, and never the base" =
  let s = derive "session" and c = derive "csrf" in
  s <> c && s = derive "session" && s <> base () && String.length s = 32
