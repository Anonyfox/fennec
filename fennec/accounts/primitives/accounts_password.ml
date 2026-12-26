type hasher = {
  hash : password:string -> string;
  verify : password:string -> hash:string -> bool;
  is_current : hash:string -> bool;
}

let secure_random (n : int) : string =
  match open_in_bin "/dev/urandom" with
  | ic -> Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () -> really_input_string ic n)
  | exception Sys_error msg ->
    failwith ("Fennec.Accounts.Password: secure randomness unavailable (/dev/urandom): " ^ msg)

let b64e s = Base64.encode_string ~alphabet:Base64.uri_safe_alphabet ~pad:false s
let b64d s = match Base64.decode ~alphabet:Base64.uri_safe_alphabet ~pad:false s with Ok x -> Some x | Error _ -> None

let constant_eq (a : string) (b : string) : bool =
  String.length a = String.length b
  &&
  let acc = ref 0 in
  String.iteri (fun i c -> acc := !acc lor (Char.code c lxor Char.code b.[i])) a;
  !acc = 0

let%fixture hmac_sha256 ~key msg = Digestif.SHA256.(to_raw_string (hmac_string ~key msg))

let%fixture int32_be n =
  String.init 4 (fun i -> Char.chr ((n lsr ((3 - i) * 8)) land 0xff))

let%fixture xor_into acc block =
  for i = 0 to Bytes.length acc - 1 do
    Bytes.set acc i (Char.chr (Char.code (Bytes.get acc i) lxor Char.code block.[i]))
  done

(* PBKDF2-HMAC-SHA256's first 32-byte block, in C (accounts_pbkdf2_stubs.c). In OCaml the 600k rounds
   cost seconds in bytecode — the dev server and every test instance, where each sign-in waited 3–6 s.
   In C a round is two SHA-256 compressions in either backend (the HMAC pads absorbed once), on the
   ARMv8 SHA-256 instructions where the build targets them (~10x the OCaml path natively on Apple
   Silicon), run with the runtime released. The known-answer + differential tests below pin the bytes. *)
external pbkdf2_c : string -> string -> int -> string = "fennec_pbkdf2_sha256"

let pbkdf2_sha256 ~password ~salt ~iterations =
  if iterations <= 0 then invalid_arg "Fennec.Accounts.Password.password_hasher: iterations must be positive";
  pbkdf2_c password salt iterations

(* PBKDF2-HMAC-SHA256 known answers (first 32-byte block): RFC 7914 §11 (c=1) and the widely published
   "password"/"salt" vectors (c=2, c=4096) — pins the derivation itself, not just hash/verify symmetry *)
let%test "pbkdf2_sha256 matches the published test vectors (and plain HMAC for a key over one block)" =
  let hex s = String.concat "" (List.map (fun c -> Printf.sprintf "%02x" (Char.code c)) (List.of_seq (String.to_seq s))) in
  hex (pbkdf2_sha256 ~password:"passwd" ~salt:"salt" ~iterations:1)
  = "55ac046e56e3089fec1691c22544b605f94185216dde0465e68b9d57c20dacbc"
  && hex (pbkdf2_sha256 ~password:"password" ~salt:"salt" ~iterations:2)
     = "ae4d0c95af6b46d32d0adff928f06dd02a303f8ef3c251dfd6e2d85a95474c43"
  && hex (pbkdf2_sha256 ~password:"password" ~salt:"salt" ~iterations:4096)
     = "c5e478d59288c841aa530db6845c4c8d962893a001ce4e11a4963873aa98134a"
  && (let long = String.make 100 'k' in
      pbkdf2_sha256 ~password:long ~salt:"s" ~iterations:1 = hmac_sha256 ~key:long ("s" ^ int32_be 1))

(* the C stretch against the textbook definition over digestif's HMAC, at every salt length that moves
   the padding (0–130 bytes: the 55/56/64 boundaries), keys under, at and over one block *)
let%test "pbkdf2_sha256 (C) = the textbook PBKDF2 over digestif's HMAC, across the padding boundaries" =
  let reference ~password ~salt ~iterations =
    let u = ref (hmac_sha256 ~key:password (salt ^ int32_be 1)) in
    let acc = Bytes.of_string !u in
    for _ = 2 to iterations do
      u := hmac_sha256 ~key:password !u;
      xor_into acc !u
    done;
    Bytes.unsafe_to_string acc
  in
  List.for_all
    (fun password ->
      List.for_all
        (fun n ->
          let salt = String.init n (fun i -> Char.chr ((i * 37 + n) land 0xff)) in
          pbkdf2_sha256 ~password ~salt ~iterations:3 = reference ~password ~salt ~iterations:3)
        (List.init 131 Fun.id))
    [ ""; "pw"; String.make 63 'a'; String.make 64 'b'; String.make 65 'c'; String.make 200 '\xff' ]

(* WHERE the key stretch runs. 0.1–0.5 s of pure CPU per sign-in / sign-up: run inline on an Eio
   domain, it stalls every other fiber that domain serves for that long (a sign-in burst = a stalled
   server). [Fennec.serve] installs a runner that submits it to a worker-domain pool; the default —
   tests, the operator CLI, any non-Eio caller — runs it inline. Only the stretch moves: the salt is
   drawn and the result encoded/compared on the caller's domain. *)
let runner : ((unit -> string) -> string) Atomic.t = Atomic.make (fun f -> f ())
let set_runner r = Atomic.set runner r
let stretch ~password ~salt ~iterations = (Atomic.get runner) (fun () -> pbkdf2_sha256 ~password ~salt ~iterations)

let default_iterations = Atomic.make 600_000

let password_hasher ?iterations () =
  if Option.fold ~none:false ~some:(fun n -> n <= 0) iterations then invalid_arg "Fennec.Accounts.Password.password_hasher: iterations must be positive";
  let rounds () = match iterations with Some n -> n | None -> Atomic.get default_iterations in
  let hash ~password =
    let iterations = rounds () in
    let salt = secure_random 16 in
    let derived = stretch ~password ~salt ~iterations in
    String.concat "$" [ "pbkdf2-sha256"; string_of_int iterations; b64e salt; b64e derived ]
  in
  let verify ~password ~hash =
    match String.split_on_char '$' hash with
    | [ "pbkdf2-sha256"; iter_s; salt_s; derived_s ] -> (
      match (int_of_string_opt iter_s, b64d salt_s, b64d derived_s) with
      | Some iterations, Some salt, Some expected when iterations > 0 ->
        constant_eq expected (stretch ~password ~salt ~iterations)
      | _ -> false)
    | _ -> false
  in
  let is_current ~hash =
    match String.split_on_char '$' hash with "pbkdf2-sha256" :: n :: _ -> int_of_string_opt n = Some (rounds ()) | _ -> false
  in
  { hash; verify; is_current }

let%test "password_hasher verifies matching passwords and rejects wrong ones" =
  let h = password_hasher ~iterations:2 () in
  let hash = h.hash ~password:"correct horse battery staple" in
  h.verify ~password:"correct horse battery staple" ~hash && not (h.verify ~password:"wrong" ~hash)

let%test "a hash is a current one as long as a new one would have as many rounds" =
  let few = password_hasher ~iterations:2 () and more = password_hasher ~iterations:3 () in
  let hash = few.hash ~password:"pw" in
  few.is_current ~hash && more.verify ~password:"pw" ~hash
  && not (more.is_current ~hash || few.is_current ~hash:"$2b$10$N9qo8uLOickgx2ZMRZoMye" || few.is_current ~hash:"")

let%test "default hasher uses the OWASP-2023 iteration floor (600k) [budget 1500ms: running 600k PBKDF2 iterations is the point]" =
  let h = password_hasher () in
  let hash = h.hash ~password:"pw" in
  (match String.split_on_char '$' hash with [ "pbkdf2-sha256"; iters; _; _ ] -> iters = "600000" | _ -> false)
  && h.verify ~password:"pw" ~hash

let%fixture raises_invalid_arg f = match f () with exception Invalid_argument _ -> true | _ -> false

let%test "password_hasher rejects invalid hashes and iterations" =
  let h = password_hasher ~iterations:2 () in
  (not (h.verify ~password:"pw" ~hash:"not-a-hash"))
  && (not (h.verify ~password:"pw" ~hash:"pbkdf2-sha256$0$salt$derived"))
  && raises_invalid_arg (fun () -> password_hasher ~iterations:0 ())

let hasher = password_hasher

type validation_error =
  | Too_short of int
  | Too_long of int
  | Missing_lowercase
  | Missing_uppercase
  | Missing_digit
  | Missing_symbol
  | Contains_email
  | Contains_username
  | Banned

let string_of_validation_error = function
  | Too_short n -> Printf.sprintf "Password must be at least %d characters" n
  | Too_long n -> Printf.sprintf "Password must be at most %d characters" n
  | Missing_lowercase -> "Password must contain a lowercase letter"
  | Missing_uppercase -> "Password must contain an uppercase letter"
  | Missing_digit -> "Password must contain a digit"
  | Missing_symbol -> "Password must contain a symbol"
  | Contains_email -> "Password must not contain the email address"
  | Contains_username -> "Password must not contain the username"
  | Banned -> "Password is too common"

let describe_errors = function
  | [] -> ""
  | errors -> String.concat "; " (List.map string_of_validation_error errors)

let%test "describe_errors is stable and concise" =
  describe_errors [ Too_short 8; Missing_digit ] =
  "Password must be at least 8 characters; Password must contain a digit"

type policy = {
  min_length : int;
  max_length : int option;
  require_lowercase : bool;
  require_uppercase : bool;
  require_digit : bool;
  require_symbol : bool;
  reject_email : bool;
  reject_username : bool;
  banned : string list;
}

let default_banned =
  [
    "password";
    "password1";
    "123456";
    "12345678";
    "qwerty";
    "letmein";
    "admin";
    "welcome";
    "iloveyou";
    "changeme";
  ]

let normalize s = String.lowercase_ascii (String.trim s)

let policy ?(min_length = 8) ?(max_length = Some 1024) ?(require_lowercase = false)
    ?(require_uppercase = false) ?(require_digit = false) ?(require_symbol = false)
    ?(reject_email = true) ?(reject_username = true) ?(banned = default_banned) () =
  if min_length <= 0 then invalid_arg "Fennec.Accounts.Password.policy: min_length must be positive";
  (match max_length with
  | Some n when n < min_length ->
    invalid_arg "Fennec.Accounts.Password.policy: max_length must be at least min_length"
  | _ -> ());
  {
    min_length;
    max_length;
    require_lowercase;
    require_uppercase;
    require_digit;
    require_symbol;
    reject_email;
    reject_username;
    banned = List.filter_map (fun s -> let s = normalize s in if s = "" then None else Some s) banned;
  }

let%test "policy constructor validates bounds" =
  raises_invalid_arg (fun () -> policy ~min_length:0 ())
  && raises_invalid_arg (fun () -> policy ~min_length:10 ~max_length:(Some 9) ())

let default_policy = policy ()

let strict_policy =
  policy ~min_length:12 ~require_lowercase:true ~require_uppercase:true ~require_digit:true
    ~require_symbol:true ()

let contains pred s =
  let found = ref false in
  String.iter (fun c -> if pred c then found := true) s;
  !found

let contains_lower s = contains (function 'a' .. 'z' -> true | _ -> false) s
let contains_upper s = contains (function 'A' .. 'Z' -> true | _ -> false) s
let contains_digit s = contains (function '0' .. '9' -> true | _ -> false) s

let contains_symbol s =
  contains
    (function
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' -> false
      | c -> Char.code c >= 0x21 && Char.code c <= 0x7e)
    s

let string_contains ~needle haystack =
  let n = String.length needle in
  let h = String.length haystack in
  n > 0
  && h >= n
  &&
  let rec loop i =
    i + n <= h && (String.sub haystack i n = needle || loop (i + 1))
  in
  loop 0

let validate ?email ?username ?(policy = default_policy) password =
  let lower = normalize password in
  let add_if cond err acc = if cond then err :: acc else acc in
  let errors =
    []
    |> add_if (String.length password < policy.min_length) (Too_short policy.min_length)
    |> add_if
         (match policy.max_length with Some max -> String.length password > max | None -> false)
         (Too_long (Option.value ~default:0 policy.max_length))
    |> add_if (policy.require_lowercase && not (contains_lower password)) Missing_lowercase
    |> add_if (policy.require_uppercase && not (contains_upper password)) Missing_uppercase
    |> add_if (policy.require_digit && not (contains_digit password)) Missing_digit
    |> add_if (policy.require_symbol && not (contains_symbol password)) Missing_symbol
    |> add_if
         (policy.reject_email
         &&
         match Option.map normalize email with
         | Some email when email <> "" -> string_contains ~needle:email lower
         | _ -> false)
         Contains_email
    |> add_if
         (policy.reject_username
         &&
         match Option.map normalize username with
         | Some username when username <> "" -> string_contains ~needle:username lower
         | _ -> false)
         Contains_username
    |> add_if (List.exists (String.equal lower) policy.banned) Banned
    |> List.rev
  in
  match errors with [] -> Ok () | errors -> Error errors

let%test "default policy accepts long non-common passwords" =
  validate "correct horse battery staple" = Ok ()

let%test "strict policy requires character classes" =
  match validate ~policy:strict_policy "alllowercasepassword" with
  | Ok () -> false
  | Error errors ->
    List.mem Missing_uppercase errors
    && List.mem Missing_digit errors
    && List.mem Missing_symbol errors
    && not (List.mem Missing_lowercase errors)

let%test "strict policy accepts mixed strong password" =
  validate ~policy:strict_policy "CorrectHorse1!" = Ok ()

let%test "custom policy can disable email and username rejection" =
  let policy = policy ~reject_email:false ~reject_username:false () in
  validate ~policy ~email:"ada@example.com" ~username:"ada" "ada@example.com-ada-long" = Ok ()

let%fixture has_error pred = function
  | Ok () -> false
  | Error errors -> List.exists pred errors

let%test "default policy rejects short and common passwords" =
  has_error (function Too_short 8 -> true | _ -> false) (validate "short")
  && has_error (function Banned -> true | _ -> false) (validate "password")

let%test "policy can reject email and username substrings" =
  has_error (function Contains_email -> true | _ -> false)
    (validate ~email:"ADA@example.com" "x-ada@example.com-y")
  && has_error (function Contains_username -> true | _ -> false)
       (validate ~username:"AdaLovelace" "x-adalovelace-y")

let is_valid ?email ?username ?policy password =
  match validate ?email ?username ?policy password with Ok () -> true | Error _ -> false
