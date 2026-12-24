(* Brute-force throttle for the account auth methods. A token bucket per (rule, key): up to
   [capacity] tokens, refilled at [per_second] tokens/sec, one attempt spends one. Login is charged
   against TWO dimensions at once — the client IP and the login selector (account) — so it is denied
   the moment EITHER is exhausted; createUser is charged per IP. Same algorithm as [Rate_limit] (the
   HTTP middleware), but keyed on application identity (account selector) rather than the socket, and
   surfaced as a result the method handler turns into a DDP error instead of an HTTP 429.

   The table is mutex-guarded (correct across worker domains) and a gated GC sweep — at most once per
   [sweep_interval] — drops every fully-recovered bucket (one whose tokens would have refilled to its
   own capacity), keeping the request path amortized O(1) and bounding the table against a
   spoofed-key DoS. *)

type limit = { capacity : float; per_second : float }

let limit ~max_attempts ~window =
  if max_attempts <= 0 then invalid_arg "Accounts_rate_limit.limit: ~max_attempts must be positive";
  if window <= 0. then invalid_arg "Accounts_rate_limit.limit: ~window must be positive";
  { capacity = float_of_int max_attempts; per_second = float_of_int max_attempts /. window }

(* Meteor's DDPRateLimiter default for login/createUser/resetPassword: 5 attempts / 10 s. *)
let default_login = limit ~max_attempts:5 ~window:10.
let default_create_user = limit ~max_attempts:5 ~window:10.

(* Whoever reads a code off a phone gets it right within a few tries. At 480 a day it takes a year and more to guess one. *)
let default_code = limit ~max_attempts:5 ~window:900.

(* A mail that does not come is asked for again, twice perhaps. Whoever asks on fills the mailbox of somebody, or an office shares one address. *)
let default_mail = limit ~max_attempts:3 ~window:900.
let default_mail_from = limit ~max_attempts:20 ~window:900.

(* each bucket carries its own rule so the shared table can hold buckets from differently-configured
   rules and still refill / sweep each by its own capacity and rate *)
type bucket = { mutable tokens : float; mutable last : float; lim : limit }

type t = {
  enabled : bool;
  exempt : string -> bool;
  login : limit;
  create_user : limit;
  code : limit;
  mail : limit;
  mail_from : limit;
  table : (string, bucket) Hashtbl.t;
  mu : Mutex.t;
  now : unit -> float;
  mutable last_sweep : float;
}

let make ?(now = Unix.gettimeofday) ?(enabled = true) ?(exempt = fun _ -> false) ?(login = default_login)
    ?(create_user = default_create_user) ?(code = default_code) ?(mail = default_mail)
    ?(mail_from = default_mail_from) () =
  { enabled; exempt; login; create_user; code; mail; mail_from; table = Hashtbl.create 256; mu = Mutex.create (); now;
    last_sweep = neg_infinity }

(* how often the per-request path may run the O(n) GC sweep (seconds) *)
let sweep_interval = 60.0

(* a bucket whose tokens would have refilled to its own capacity by [now] carries zero rate debt — a
   later request recreates an identical full bucket, so dropping it is behavior-preserving *)
let recovered ~now b = b.tokens +. (Float.max 0. (now -. b.last) *. b.lim.per_second) >= b.lim.capacity

let sweep_dead ~now table =
  let dead = Hashtbl.fold (fun k b acc -> if recovered ~now b then k :: acc else acc) table [] in
  List.iter (Hashtbl.remove table) dead

(* find-or-create a bucket and refill it by elapsed time (never negative if the clock jumps back,
   capped at capacity); the table mutex must already be held *)
let refilled t ~now key lim =
  let b =
    match Hashtbl.find_opt t.table key with
    | Some b -> b
    | None ->
      let b = { tokens = lim.capacity; last = now; lim } in
      Hashtbl.replace t.table key b;
      b
  in
  b.tokens <- Float.min b.lim.capacity (b.tokens +. (Float.max 0. (now -. b.last) *. b.lim.per_second));
  b.last <- now;
  b

let retry_after b =
  let secs = if b.lim.per_second > 0. then (1.0 -. b.tokens) /. b.lim.per_second else 1.0 in
  max 1 (int_of_float (Float.ceil secs))

(* charge one attempt against EVERY (key, limit) in [specs]: spend one token from each if all have
   one to give, else spend nothing and report the longest retry-after across the empty buckets. Not
   spending on denial keeps a throttled attempt from depleting the other dimension's budget. *)
let charge t (specs : (string * limit) list) : (unit, int) result =
  if not t.enabled then Ok ()
  else begin
    Mutex.lock t.mu;
    Fun.protect
      ~finally:(fun () -> Mutex.unlock t.mu)
      (fun () ->
        let now = t.now () in
        if now -. t.last_sweep >= sweep_interval then begin
          t.last_sweep <- now;
          sweep_dead ~now t.table
        end;
        let buckets = List.map (fun (key, lim) -> refilled t ~now key lim) specs in
        if List.for_all (fun b -> b.tokens >= 1.0) buckets then begin
          List.iter (fun b -> b.tokens <- b.tokens -. 1.0) buckets;
          Ok ()
        end
        else
          Error (List.fold_left (fun acc b -> if b.tokens >= 1.0 then acc else max acc (retry_after b)) 1 buckets))
  end

let allowed t ~key rule = charge t [ (key, rule) ]

let code_key account = "code\000account\000" ^ account
let code_allowed t ~account = allowed t ~key:(code_key account) t.code
let code_fitted t ~account = Mutex.protect t.mu (fun () -> Hashtbl.remove t.table (code_key account))

let exempted t = function Some ip -> t.exempt ip | None -> false

(* both count: the one that it is about, and the one that asks *)
let for_both t what ~ip ~account of_account of_ip =
  if exempted t ip then Ok ()
  else
    let from ip = (what ^ "\000ip\000" ^ Paw.Ip.counts_as ip, of_ip) in
    charge t ((what ^ "\000account\000" ^ account, of_account) :: Option.to_list (Option.map from ip))

let login_allowed t ~ip ~account = for_both t "login" ~ip ~account t.login t.login
let mail_allowed t ~ip ~account = for_both t "mail" ~ip ~account t.mail t.mail_from

let create_user_allowed t ~ip =
  if exempted t ip then Ok ()
  else
  (* unknown IP → one shared bucket, so a missing source address fails CLOSED (one shared limit) *)
  charge t [ ("createUser\000ip\000" ^ (match ip with Some ip -> Paw.Ip.counts_as ip | None -> "\000anon"), t.create_user) ]

(* ──── accounts_rate_limit tests ──── *)

let fixed c = make ~now:(fun () -> c) ()
let ip = Some "1.2.3.4"

let%test "an exempt caller is never charged, everyone else still is" =
  let t = make ~now:(fun () -> 0.) ~exempt:(fun ip -> ip = "127.0.0.1") () in
  let local () = login_allowed t ~ip:(Some "127.0.0.1") ~account:"email:ada@x" in
  List.for_all (fun _ -> local () = Ok () && create_user_allowed t ~ip:(Some "127.0.0.1") = Ok ()) (List.init 20 Fun.id)
  && List.for_all (fun _ -> login_allowed t ~ip ~account:"email:bo@x" = Ok ()) [ 1; 2; 3; 4; 5 ]
  && Result.is_error (login_allowed t ~ip ~account:"email:bo@x")

let%test "whoever tries many accounts, each from another address of the same network, is stopped" =
  let t = fixed 0. and from n = Some (Printf.sprintf "2001:db8:1:2::%x" n) in
  let logins = List.init 6 (fun n -> login_allowed t ~ip:(from n) ~account:(Printf.sprintf "email:%d@x" n)) and signups = List.init 6 (fun n -> create_user_allowed t ~ip:(from n)) in
  let passed = List.length (List.filter (( = ) (Ok ())) logins) and made = List.length (List.filter (( = ) (Ok ())) signups) in
  passed = 5 && made = 5 && login_allowed t ~ip:(Some "2001:db8:1:3::1") ~account:"email:9@x" = Ok ()

let%test "only wrong codes count, for the account, and then one can be tried every three minutes" =
  let now = ref 0. in
  let t = make ~now:(fun () -> !now) () in
  let tries account n = List.length (List.filter (fun _ -> code_allowed t ~account = Ok ()) (List.init n Fun.id)) in
  let four = tries "ada" 4 in
  code_fitted t ~account:"ada";
  let five = tries "ada" 9 and other = tries "bob" 1 in
  now := 179.;
  let too_early = tries "ada" 1 in
  now := 181.;
  (four, five, other, too_early, tries "ada" 2) = (4, 5, 1, 0, 1)

let%test "a mailbox gets three mails at once and then one in five minutes, and one address asks for twenty mailboxes" =
  let now = ref 0. in
  let t = make ~now:(fun () -> !now) () in
  let asks ?(ip = ip) account n = List.length (List.filter (fun _ -> mail_allowed t ~ip ~account = Ok ()) (List.init n Fun.id)) in
  let elsewhere = Some "5.6.7.8" in
  let first = asks "ada" 9 and others = List.fold_left (fun sum n -> sum + asks (string_of_int n) 1) 0 (List.init 30 Fun.id) in
  let also_from_there = asks ~ip:elsewhere "ada" 1 and bob = asks ~ip:elsewhere "bob" 1 in
  now := 301.;
  (first, others, also_from_there, bob, asks ~ip:elsewhere "ada" 2) = (3, 17, 0, 1, 1)

let%test "a limit of one's own, for each key, and what is over can be tried again when it says" =
  let now = ref 0. in
  let t = make ~now:(fun () -> !now) () and rule = limit ~max_attempts:2 ~window:4. in
  let howl who = allowed t ~key:("howl " ^ who) rule in
  let at_once = List.map howl [ "ada"; "ada"; "bob" ] and more = howl "ada" in
  now := 2.;
  at_once = [ Ok (); Ok (); Ok () ] && more = Error 2 && howl "ada" = Ok () && howl "ada" = Error 2

let%test "limit rejects non-positive configuration" =
  let bad f = match f () with exception Invalid_argument _ -> true | _ -> false in
  bad (fun () -> limit ~max_attempts:0 ~window:10.) && bad (fun () -> limit ~max_attempts:5 ~window:0.)

let%test "login: five attempts pass, the sixth is throttled (Meteor's 5/10s default)" =
  let t = fixed 0. in
  let one () = login_allowed t ~ip ~account:"email:ada@x" in
  List.for_all (fun _ -> one () = Ok ()) [ 1; 2; 3; 4; 5 ]
  && (match one () with Error retry -> retry >= 1 | Ok () -> false)

let%test "login: distinct accounts get independent buckets" =
  (* isolate the account dimension with ip:None; a's exhaustion must not spill onto b *)
  let t = fixed 0. in
  let attempt account = login_allowed t ~ip:None ~account in
  List.iter (fun _ -> ignore (attempt "email:a@x")) [ 1; 2; 3; 4; 5 ];
  (match attempt "email:a@x" with Error _ -> true | Ok () -> false) && attempt "email:b@x" = Ok ()

let%test "login: the account bucket throttles even when the attacker rotates IPs" =
  (* five guesses at one account from five different IPs exhaust the per-account bucket; a sixth from
     a fresh IP (its own IP bucket full) is still denied — cross-IP account protection *)
  let t = fixed 0. in
  let attempt n = login_allowed t ~ip:(Some (Printf.sprintf "10.0.0.%d" n)) ~account:"email:victim@x" in
  List.for_all (fun n -> attempt n = Ok ()) [ 1; 2; 3; 4; 5 ]
  && (match attempt 6 with Error _ -> true | Ok () -> false)

let%test "login: the IP bucket throttles a spray across many accounts" =
  let t = fixed 0. in
  let attempt n = login_allowed t ~ip ~account:(Printf.sprintf "email:user%d@x" n) in
  List.for_all (fun n -> attempt n = Ok ()) [ 1; 2; 3; 4; 5 ]
  && (match attempt 6 with Error _ -> true | Ok () -> false)

let%test "login with no client IP still throttles per account" =
  let t = fixed 0. in
  let one () = login_allowed t ~ip:None ~account:"email:ada@x" in
  List.for_all (fun _ -> one () = Ok ()) [ 1; 2; 3; 4; 5 ] && (match one () with Error _ -> true | _ -> false)

let%test "buckets refill over time (a throttled key recovers)" =
  let clock = ref 0. in
  let t = make ~now:(fun () -> !clock) () in
  let one () = login_allowed t ~ip ~account:"email:ada@x" in
  List.iter (fun _ -> ignore (one ())) [ 1; 2; 3; 4; 5 ];
  let blocked = match one () with Error _ -> true | Ok () -> false in
  clock := 4.0 (* +4s @ 0.5 tok/s ⇒ +2 tokens *);
  blocked && one () = Ok () && one () = Ok () && (match one () with Error _ -> true | _ -> false)

let%test "a throttled login spends nothing from the still-healthy dimension" =
  (* exhaust the account bucket from IP A, then attempt from IP B: B is denied (account empty) but its
     own IP bucket must be untouched — once the account recovers, B still has its full burst *)
  let clock = ref 0. in
  let t = make ~now:(fun () -> !clock) () in
  let a = Some "1.1.1.1" and b = Some "2.2.2.2" in
  List.iter (fun _ -> ignore (login_allowed t ~ip:a ~account:"email:v@x")) [ 1; 2; 3; 4; 5 ];
  let b_denied = match login_allowed t ~ip:b ~account:"email:v@x" with Error _ -> true | Ok () -> false in
  clock := 20.0 (* fully refill the account bucket *);
  (* B should now get a full five — proving its IP bucket never lost the earlier denied token *)
  b_denied && List.for_all (fun _ -> login_allowed t ~ip:b ~account:"email:v@x" = Ok ()) [ 1; 2; 3; 4; 5 ]

let%test "createUser: throttled per IP, independent IPs unaffected" =
  let t = fixed 0. in
  let one ip = create_user_allowed t ~ip in
  List.for_all (fun _ -> one (Some "9.9.9.9") = Ok ()) [ 1; 2; 3; 4; 5 ]
  && (match one (Some "9.9.9.9") with Error _ -> true | Ok () -> false)
  && one (Some "8.8.8.8") = Ok ()

let%test "createUser with unknown IP shares one fail-closed bucket" =
  let t = fixed 0. in
  List.for_all (fun _ -> create_user_allowed t ~ip:None = Ok ()) [ 1; 2; 3; 4; 5 ]
  && (match create_user_allowed t ~ip:None with Error _ -> true | _ -> false)

let%test "disabled limiter always passes" =
  let t = make ~enabled:false ~now:(fun () -> 0.) () in
  List.for_all (fun _ -> login_allowed t ~ip ~account:"email:ada@x" = Ok ()) [ 1; 2; 3; 4; 5; 6; 7; 8 ]

let%test "configurable limits are honored" =
  let t = make ~now:(fun () -> 0.) ~login:(limit ~max_attempts:2 ~window:30.) () in
  let one () = login_allowed t ~ip ~account:"email:ada@x" in
  one () = Ok () && one () = Ok () && (match one () with Error _ -> true | _ -> false)

let%test "sweep_dead evicts fully-recovered buckets, keeps in-debt ones" =
  let l = limit ~max_attempts:5 ~window:10. (* 0.5 tok/s *) in
  let table : (string, bucket) Hashtbl.t = Hashtbl.create 8 in
  Hashtbl.replace table "full" { tokens = l.capacity; last = 0.; lim = l };
  Hashtbl.replace table "recovered" { tokens = 1.; last = 0.; lim = l } (* +4 over 8s ⇒ full *);
  Hashtbl.replace table "in_debt" { tokens = 0.; last = 7.5; lim = l } (* +0.25 over 0.5s ⇒ debt *);
  sweep_dead ~now:8.0 table;
  (not (Hashtbl.mem table "full"))
  && (not (Hashtbl.mem table "recovered"))
  && Hashtbl.mem table "in_debt"
