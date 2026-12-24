(* The life of certificates that an authority gives for a while. Each name has one of its own and is looked after by itself, so that one
   that cannot be checked keeps no other from its certificate. *)

type held = { pem : string; config : Tls.Config.server; from : float; until : float }

type site = {
  name : string;
  declared : bool;  (* or somebody has come for it *)
  mutable held : held option;
  mutable busy : bool;  (* it is looked after just now *)
  mutable failed : int;  (* so many times in a row *)
  mutable next : float;  (* then it is looked after again *)
}

type t = {
  store : Cert_store.t;
  order : show:(string -> unit) -> string -> (string, Acme_client.failure) result;
  approves : string -> bool;
  now : unit -> float;
  sleep : float -> unit;
  tell : string -> unit;
  declared : site list;
  sites : (string, site) Hashtbl.t; (* every domain of the server reads this *)
  lock : Mutex.t;
  wishes : site Eio.Stream.t;
  changed : Eio.Condition.t;
}

(* ──── in words ──── *)

let day at = match Ptime.of_float_s at with Some time -> (let y, m, d = Ptime.to_date time in Printf.sprintf "%d-%02d-%02d" y m d) | None -> "an unknown day"
let span seconds = if seconds < 120. then Printf.sprintf "%.0f s" seconds else if seconds < 7200. then Printf.sprintf "%.0f min" (seconds /. 60.) else Printf.sprintf "%.0f h" (seconds /. 3600.)

(* ──── what is kept for a name ──── *)

(* where a name is proven through the DNS: at the same place as all the names right below it *)
let below name = if String.starts_with ~prefix:"*." name then String.sub name 2 (String.length name - 2) else name

let read pem =
  match X509.Certificate.decode_pem_multiple pem with
  | Ok (own :: _) -> (
    let from, until = X509.Certificate.validity own in
    match Tls_termination.of_pem ~cert:pem ~key:pem with
    | config -> Some { pem; config; from = Ptime.to_float_s from; until = Ptime.to_float_s until }
    | exception Failure _ -> None)
  | Ok [] | Error _ -> None

let hold t site held =
  site.held <- Some held;
  t.tell (Printf.sprintf "%s has a certificate until %s" site.name (day held.until))

(* The newer one is for both, this process and the store: another process may have got it, or the store could not take it when it came. *)
let agree t site =
  let key = site.name ^ ".pem" and until = Option.fold ~none:neg_infinity ~some:(fun (one : held) -> one.until) in
  let kept = Option.bind (t.store.get key) read in
  match (kept, site.held) with
  | Some kept, held when kept.until > until held -> hold t site kept
  | kept, Some held when held.until > until kept -> t.store.put key held.pem
  | _ -> ()

(* a third of its time is left to get the next one, whether that is a month or two days *)
let renewal { from; until; _ } = until -. ((until -. from) /. 3.)
let due t site = match site.held with None -> true | Some held -> renewal held <= t.now ()

(* ──── orders ──── *)

let hour = 3600.

(* An authority allows so many failed checks of a name within an hour, for all processes together, and those that have ended count too. *)
let allowed = 5

let failures t name =
  let recent at = at <= t.now () && t.now () -. at < hour in
  String.split_on_char '\n' (Option.value (t.store.get name) ~default:"") |> List.filter_map float_of_string_opt |> List.filter recent

let order t site : (unit, Acme_client.failure) result =
  let noted = below site.name ^ ".failed" in
  match failures t noted with
  | oldest :: _ as failed when List.length failed >= allowed ->
    Error { why = Printf.sprintf "%d checks have failed within an hour, and the authority allows no more" allowed; checked = false; again_in = Some (oldest +. hour -. t.now ()) }
  | failed -> (
    if failed = [] then t.store.delete noted;
    let proof = site.name ^ ".challenge" in
    match Fun.protect ~finally:(fun () -> t.store.delete proof) (fun () -> t.order ~show:(t.store.put proof) site.name) with
    | Ok pem -> (
      match read pem with
      | None -> Error { why = "what the authority gave is no certificate for the key that was made for it"; checked = false; again_in = None }
      | Some held ->
        hold t site held;
        t.store.put (site.name ^ ".pem") pem;
        Ok ())
    | Error failure ->
      if failure.checked then t.store.put noted (String.concat "\n" (List.map (Printf.sprintf "%.0f") (failed @ [ t.now () ])));
      Error failure)

let rec look ?(tries = 300) t site =
  agree t site;
  if not (due t site) then Ok ()
  else begin
    let outcome = ref None in
    ignore (t.store.with_lease (below site.name) (fun () -> agree t site; outcome := Some (if due t site then order t site else Ok ())));
    match !outcome with
    | Some outcome -> outcome
    | None when tries = 0 -> Error { why = "another order for it has been under way for ten minutes"; checked = false; again_in = None }
    | None -> t.sleep 2.; look ~tries:(tries - 1) t site
  end

(* half a minute after the first failure, then twice as long each time, up to an hour *)
let pause failed = Float.min hour (30. *. Float.pow 2. (float (failed - 1)))

let look_after t site =
  site.busy <- true;
  let outcome = match look t site with outcome -> outcome | exception (Eio.Cancel.Cancelled _ as e) -> raise e | exception e -> Error (Acme_client.failure e) in
  (match outcome with
  | Ok () ->
    site.failed <- 0;
    (* a clock that is wrong makes each one due at once *)
    site.next <- Float.max (t.now () +. hour) (Option.fold ~none:0. ~some:renewal site.held)
  | Error { why; again_in; _ } ->
    site.failed <- site.failed + 1;
    let pause = Float.max (pause site.failed) (Option.value again_in ~default:0.) in
    site.next <- t.now () +. pause;
    t.tell
      (match site.held with
      | None -> Printf.sprintf "no certificate for %s yet, the next try is in %s: %s" site.name (span pause) why
      | Some { until; _ } when not (due t site) ->
        Printf.sprintf "the certificate for %s until %s could not be kept, so that a server which starts anew has to order another. The next try is in %s: %s" site.name (day until) (span pause) why
      | Some { until; _ } ->
        Printf.sprintf "no new certificate for %s, whose old one %s on %s, the next try is in %s: %s" site.name (if t.now () < until then "ends" else "ended") (day until) (span pause) why));
  site.busy <- false;
  Eio.Condition.broadcast t.changed

(* in steps, for the clock of a machine may be set, or stand still while it sleeps *)
let rec rest t site =
  let left = site.next -. t.now () in
  if left > 0. then (t.sleep (Float.min left hour); rest t site)

(* of the app, which may not be able to say *)
let approved t name ~else_ =
  try t.approves name with
  | Eio.Cancel.Cancelled _ as e -> raise e
  | e -> t.tell (Printf.sprintf "whether %s may have a certificate is not known, since ~on_demand raised: %s" name (Acme_client.failure e).why); else_

let rec life t site =
  look_after t site;
  if site.declared then (rest t site; life t site)
  else if site.held <> None then begin
    rest t site;
    if approved t site.name ~else_:true then life t site else Mutex.protect t.lock (fun () -> Hashtbl.remove t.sites site.name)
  end
  (* else it has to wait until somebody comes again *)

let keep ~sw t =
  let look_after site = Eio.Fiber.fork_daemon ~sw (fun () -> life t site; `Stop_daemon) in
  let begin_ site =
    if site.held = None then t.tell (Printf.sprintf "%s has no certificate yet, and nobody gets an answer there until one has come. It is being ordered" site.name);
    look_after site
  in
  List.iter begin_ t.declared;
  Eio.Fiber.fork_daemon ~sw (fun () -> while true do look_after (Eio.Stream.take t.wishes) done; `Stop_daemon)

(* ──── for each connection ──── *)

let known t name =
  let any_below = match String.index_opt name '.' with Some dot -> "*" ^ String.sub name dot (String.length name - dot) | None -> name in
  Mutex.protect t.lock (fun () -> match Hashtbl.find_opt t.sites name with Some site -> Some site | None -> Hashtbl.find_opt t.sites any_below)

(* "" and "." are names, too: of the root of all domains *)
let is_host name = match Domain_name.of_string name with Ok name -> Domain_name.count_labels name > 0 && Result.is_ok (Domain_name.host name) | Error _ -> false
let site ~declared name = { name; declared; held = None; busy = declared; failed = 0; next = 0. }

(* nobody looks after it: somebody has come for it before, and there was none to be had *)
let is_idle t (site : site) = not (site.declared || site.busy || site.held <> None || t.now () < site.next)

let wish t name =
  Mutex.protect t.lock @@ fun () ->
  let site = match Hashtbl.find_opt t.sites name with Some site -> site | None -> (let site = site ~declared:false name in Hashtbl.add t.sites name site; site) in
  if is_idle t site then (site.busy <- true; Eio.Stream.add t.wishes site);
  site

let certificate t wanted =
  let config site = Option.map (fun held -> held.config) site.held in
  let after_the_look site = Eio.Condition.loop_no_mutex t.changed (fun () -> if site.busy && site.held = None then None else Some (config site)) in
  let first () = List.find_map config t.declared in
  match Option.map String.lowercase_ascii wanted with
  | None -> first ()
  | Some name -> (
    match known t name with
    | Some site when not (is_idle t site) -> after_the_look site
    | Some _ | None -> if is_host name && approved t name ~else_:false then after_the_look (wish t name) else first ())

(* anybody asks, for any host: a store that an app has made gets to see nothing but names *)
let proof t ~host ~token =
  let host = String.lowercase_ascii host in
  match if is_host host then t.store.get (host ^ ".challenge") else None with
  | Some shown when token <> "" && String.starts_with ~prefix:(token ^ ".") shown -> Some shown
  | _ -> None

let make ~now ~sleep ~tell ~store ~order ?(on_demand = fun _ -> false) names =
  let sites = Hashtbl.create 8 in
  let declared = List.map (fun name -> let site = site ~declared:true name in Hashtbl.replace sites name site; site) names in
  let t = { store; order; approves = on_demand; now; sleep; tell; declared; sites; lock = Mutex.create (); wishes = Eio.Stream.create max_int; changed = Eio.Condition.create () } in
  (* what is wrong with a store is told of when the name is looked after *)
  List.iter (fun site -> try agree t site with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ()) declared;
  t

(* ──── tests ──── *)

let days = 86400.

(* what an authority gives now, for so long *)
let%fixture given_ ~now ?(lasts = 90. *. days) name =
  Mirage_crypto_rng_unix.use_default ();
  let key = X509.Private_key.generate `P256 and subject = Common_name.subject name in
  let request = Result.get_ok (X509.Signing_request.create subject key) in
  let extensions = X509.Extension.(singleton Subject_alt_name (false, X509.General_name.(singleton DNS [ name ]))) in
  let time at = Option.get (Ptime.of_float_s (Float.of_int (int_of_float at))) in
  let certificate = Result.get_ok (X509.Signing_request.sign request ~valid_from:(time now) ~valid_until:(time (now +. lasts)) ~extensions key subject) in
  X509.Private_key.encode_pem key ^ X509.Certificate.encode_pem certificate

(* A server that runs for so long. Its orders are answered by [authority]; it gives the times of these, and what the log has. [meanwhile]
   gets the certificates. *)
let%fixture lives_ ?(store = Cert_store.memory ()) ?on_demand ?(names = [ "a.test" ]) ~for_ ~authority meanwhile =
  Fast_clock.run @@ fun ~timeout:_ ~sleep ~now ->
  let orders = ref [] and log = ref [] in
  let order ~show name = orders := (name, now ()) :: !orders; authority ~now ~sleep ~show name in
  Eio.Switch.run (fun sw ->
      let t = make ~now ~sleep ~tell:(fun line -> log := line :: !log) ~store ~order ?on_demand names in
      keep ~sw t;
      meanwhile t ~sleep;
      sleep for_);
  (List.rev !orders, List.rev !log)

let gives_ ?lasts () ~now ~sleep:_ ~show:_ name = Ok (given_ ~now:(now ()) ?lasts name)
let refuses_ ?again_in ?(checked = false) () ~now:_ ~sleep:_ ~show:_ _ = Error { Acme_client.why = "no such name"; checked; again_in }
let nothing_ _ ~sleep:_ = ()
let same_ one other = match (one, other) with Some one, Some other -> one == other | _ -> false
let times orders = List.map (fun (_, at) -> Float.round at) orders

let%test "each is ordered at once, and anew when a third of its time is left, whether it has ninety days or six" =
  let after lasts for_ = times (fst (lives_ ~for_ ~authority:(gives_ ~lasts ()) nothing_)) in
  after (90. *. days) (130. *. days) = [ 0.; 60. *. days; 120. *. days ] && after (6. *. days) (9. *. days) = [ 0.; 4. *. days; 8. *. days ]

let%test_unit "one that cannot be had is tried again after a while, a longer one each time, and the log says why" =
  let orders, log = lives_ ~for_:(3. *. hour) ~authority:(refuses_ ()) nothing_ in
  Hunt_unit.check "the times" (times orders = [ 0.; 30.; 90.; 210.; 450.; 930.; 1890.; 3810.; 7410. ]);
  Hunt_unit.check "the log"
    (List.filteri (fun i _ -> i < 3) log
    = [
        "a.test has no certificate yet, and nobody gets an answer there until one has come. It is being ordered";
        "no certificate for a.test yet, the next try is in 30 s: no such name"; "no certificate for a.test yet, the next try is in 60 s: no such name";
      ])

let%test_unit "no more checks fail within an hour than the authority allows, by all who have the same store, however often they begin" =
  let store = Cert_store.memory () in
  let orders, log = lives_ ~store ~for_:(2. *. hour) ~authority:(refuses_ ~checked:true ()) nothing_ in
  Hunt_unit.check "five, and the next an hour after the first" (times orders = [ 0.; 30.; 90.; 210.; 450.; 3600.; 5520. ]);
  Hunt_unit.check "the log says so" (List.exists (fun line -> Hunt_unit.contains line "5 checks have failed within an hour") log);
  (* the clock of a test begins at 0 each time, and these have failed just before *)
  store.put "a.test.failed" "0\n0\n0\n0\n0";
  Hunt_unit.check "a new one waits, too" (times (fst (lives_ ~store ~for_:(1.1 *. hour) ~authority:(gives_ ()) nothing_)) = [ 3600. ]);
  Hunt_unit.check "nothing of that is kept when it is long ago" (store.get "a.test.failed" = None)

let%test "an authority that wants to be left alone for a while is" =
  times (fst (lives_ ~for_:(5. *. hour) ~authority:(refuses_ ~again_in:7200. ()) nothing_)) = [ 0.; 7200.; 14400. ]

let%test_unit "a name that cannot be had, or takes its time, holds up no other one" =
  let authority ~now ~sleep ~show = function "slow.test" -> Eio.Fiber.await_cancel () | "wrong.test" -> refuses_ () ~now ~sleep ~show "" | name -> gives_ () ~now ~sleep ~show name in
  let served t ~sleep =
    sleep 1.;
    Hunt_unit.check "the third" (certificate t (Some "a.test") <> None);
    Hunt_unit.check "who wants none, or one that is unknown, gets the first there is"
      (same_ (certificate t None) (certificate t (Some "a.test")) && same_ (certificate t (Some "x.test")) (certificate t (Some "a.test")));
    Hunt_unit.check "but not in place of one that it lacks" (certificate t (Some "wrong.test") = None)
  in
  ignore (lives_ ~names:[ "slow.test"; "wrong.test"; "a.test" ] ~for_:0. ~authority served)

let%test_unit "of two with the same store one orders, and both have it; one that begins later has it at once" =
  let store = Cert_store.memory () in
  let slowly ~now ~sleep ~show name = sleep 3.; gives_ () ~now ~sleep ~show name in
  let both t ~sleep =
    let other = make ~now:t.now ~sleep ~tell:ignore ~store ~order:(fun ~show:_ _ -> failwith "a second order") [ "a.test" ] in
    Eio.Switch.run (fun sw -> keep ~sw other; Hunt_unit.check "the other one" (certificate other (Some "a.test") <> None))
  in
  let orders, _ = lives_ ~store ~for_:1. ~authority:slowly both in
  Hunt_unit.check "one order" (times orders = [ 0. ]);
  let orders, log = lives_ ~store ~for_:1. ~authority:(refuses_ ()) (fun t ~sleep:_ -> Hunt_unit.check "at once" (certificate t (Some "a.test") <> None)) in
  Hunt_unit.check "no order" (orders = [] && log = [ "a.test has a certificate until 1970-04-01" ])

let%test_unit "whoever comes for a name that the app approves of waits for its certificate, which is kept up from then on" =
  let store = Cert_store.memory () and approved = ref [ "b.test" ] in
  let on_demand name = List.mem name !approved in
  let slowly ~now ~sleep ~show name = sleep 5.; gives_ () ~now ~sleep ~show name in
  let comes t ~sleep =
    Hunt_unit.check "one of no name that is approved" (certificate t (Some "c.test") = None && certificate t (Some "no host") = None && certificate t None = None);
    let both = Eio.Fiber.pair (fun () -> certificate t (Some "B.test")) (fun () -> certificate t (Some "b.test")) in
    Hunt_unit.check "two at the same moment" (fst both <> None && snd both <> None);
    sleep (70. *. days);
    approved := [];
    sleep (70. *. days);
    Hunt_unit.check "not after the app has changed its mind" (certificate t (Some "b.test") = None)
  in
  let orders, _ = lives_ ~store ~names:[] ~on_demand ~for_:0. ~authority:slowly comes in
  Hunt_unit.check "one order for both, and the next in time" (List.map fst orders = [ "b.test"; "b.test" ] && Float.abs ((snd (List.nth orders 1) /. days) -. 60.) < 0.01);
  (* a server that begins anew has the one from the store, which has to be kept up as well *)
  approved := [ "b.test" ];
  store.put "b.test.pem" (given_ ~now:0. "b.test");
  let orders, _ = lives_ ~store ~names:[] ~on_demand ~for_:(61. *. days) ~authority:(gives_ ()) (fun t ~sleep:_ -> Hunt_unit.check "at once" (certificate t (Some "b.test") <> None)) in
  Hunt_unit.check "and again in time" (times orders = [ 60. *. days ])

let%test_unit "one that has failed for somebody is not ordered again until its pause is over and somebody comes again" =
  let on_demand _ = true in
  let comes t ~sleep =
    let has_none () = certificate t (Some "b.test") = None in
    Hunt_unit.check "none" (has_none () && has_none ());
    sleep 31.;
    Hunt_unit.check "none again" (has_none ())
  in
  let orders, _ = lives_ ~names:[] ~on_demand ~for_:hour ~authority:(refuses_ ()) comes in
  Hunt_unit.check "two orders" (times orders = [ 0.; 31. ])

let%test_unit "what proves a name can be seen while it is ordered, by all who have the store, and with its token alone" =
  let store = Cert_store.memory () in
  let shows ~now ~sleep ~show name = show "token.thumb"; sleep 2.; gives_ () ~now ~sleep ~show name in
  let looks t ~sleep =
    let elsewhere = make ~now:t.now ~sleep ~tell:ignore ~store ~order:(fun ~show:_ _ -> assert false) [] in
    let seen t = List.map (fun (host, token) -> proof t ~host ~token <> None) [ ("a.test", "token"); ("a.test", "toke"); ("a.test", ""); ("b.test", "token") ] in
    sleep 1.;
    Hunt_unit.check "meanwhile" (seen t = [ true; false; false; false ] && seen elsewhere = seen t);
    sleep 2.;
    Hunt_unit.check "and not after it" (seen t = [ false; false; false; false ])
  in
  ignore (lives_ ~store ~for_:0. ~authority:shows looks)

let%test "a store that an app has made is only asked for names of hosts, whatever somebody writes into a request" =
  let asked = ref [] in
  let store = { (Cert_store.memory ()) with get = (fun key -> asked := key :: !asked; None) } in
  let looks t ~sleep:_ =
    asked := [];
    List.iter (fun host -> ignore (proof t ~host ~token:"token")) [ ""; "."; "../../account"; "a.test/../b"; "a b"; "x'; drop table"; "*.a.test"; "a\000b"; String.make 300 'a'; "A.test" ]
  in
  ignore (lives_ ~store ~names:[] ~for_:0. ~authority:(gives_ ()) looks);
  !asked = [ "a.test.challenge" ]

let%test_unit "a wildcard is for all names right below it" =
  let below t ~sleep =
    sleep 1.;
    let its_own = certificate t (Some "b.a.test") and of_all = certificate t (Some "x.a.test") in
    Hunt_unit.check "x has the one of all" (same_ of_all (known t "*.a.test" |> Fun.flip Option.bind (fun site -> site.held) |> Option.map (fun held -> held.config)));
    Hunt_unit.check "b its own" (its_own <> None && not (same_ its_own of_all));
    Hunt_unit.check "and one further below has neither, but the first" (same_ (certificate t (Some "y.x.a.test")) its_own)
  in
  ignore (lives_ ~names:[ "b.a.test"; "*.a.test" ] ~for_:0. ~authority:(gives_ ()) below)

let%test_unit "a name and all below it are proven at the same place, so these two are ordered one after the other, and others beside them" =
  let at_work = Hashtbl.create 4 and most = Hashtbl.create 4 in
  let add table key n = Hashtbl.replace table key (n + Option.value (Hashtbl.find_opt table key) ~default:0) in
  let authority ~now ~sleep ~show name =
    let place = below name in
    add at_work place 1;
    Hashtbl.replace most place (max (Hashtbl.find at_work place) (Option.value (Hashtbl.find_opt most place) ~default:0));
    sleep 20.;
    add at_work place (-1);
    gives_ () ~now ~sleep ~show name
  in
  let orders, _ = lives_ ~names:[ "a.test"; "*.a.test"; "b.test" ] ~for_:60. ~authority nothing_ in
  Hunt_unit.check "all of them" (List.length orders = 3);
  Hunt_unit.check "one at a time for each place" (Hashtbl.find most "a.test" = 1);
  Hunt_unit.check "and not one after the other for all" (List.assoc "b.test" orders = 0.)

let%test_unit "whoever comes while it is tried again waits as well" =
  let tries = ref 0 in
  let second ~now ~sleep ~show name = incr tries; sleep 5.; if !tries = 1 then refuses_ () ~now ~sleep ~show name else gives_ () ~now ~sleep ~show name in
  let comes t ~sleep =
    sleep 6.;
    Hunt_unit.check "nobody waits for a pause" (certificate t (Some "a.test") = None);
    sleep 30.;
    Hunt_unit.check "but for an order" (certificate t (Some "a.test") <> None)
  in
  ignore (lives_ ~for_:0. ~authority:second comes)

let%test_unit "two that come for a new name at the same moment are one wish, also when the app takes longer to say yes to one of them" =
  let asked = ref 0 and looks = ref 0 in
  let store = Cert_store.memory () in
  let counted = { store with get = (fun key -> if key = "b.test.pem" then incr looks; store.get key) } in
  let comes t ~sleep =
    let one, other = Eio.Fiber.pair (fun () -> certificate t (Some "b.test")) (fun () -> certificate t (Some "b.test")) in
    Hunt_unit.check "both have it" (same_ one other);
    (* twice for an order: before the lease, and with it *)
    Hunt_unit.check_eq "looked after by one" ~expected:"2" ~got:(string_of_int !looks);
    sleep (61. *. days);
    Hunt_unit.check_eq "and by one from then on" ~expected:"4" ~got:(string_of_int !looks)
  in
  let slowly = ref (fun _ -> ()) in
  let on_demand _ = incr asked; !slowly (if !asked = 1 then 1. else 10.); true in
  ignore (lives_ ~store:counted ~names:[] ~on_demand ~for_:0. ~authority:(gives_ ()) (fun t ~sleep -> slowly := sleep; comes t ~sleep))

let%test_unit "a store that keeps nothing is told of, and the certificate is served all the same" =
  let broken = { (Cert_store.memory ()) with put = (fun _ _ -> raise (Sys_error "/certificates: No space left on device")) } in
  let _, log = lives_ ~store:broken ~for_:1. ~authority:(gives_ ()) (fun t ~sleep:_ -> Hunt_unit.check "served" (certificate t (Some "a.test") <> None)) in
  Hunt_unit.check "told" (List.exists (fun line -> String.ends_with ~suffix:"/certificates: No space left on device" line) log)

let%test_unit "a store that is away when the server starts keeps it from nothing, however it says so" =
  let away = ref true and store = Cert_store.memory () in
  store.put "a.test.pem" (given_ ~now:0. "a.test");
  let get key = if !away then failwith "the database does not answer" else store.get key in
  let orders, log =
    lives_ ~store:{ store with get } ~for_:0. ~authority:(refuses_ ()) (fun t ~sleep ->
        Hunt_unit.check "none yet" (certificate t (Some "a.test") = None);
        away := false;
        sleep 31.;
        Hunt_unit.check "and then the one it has" (certificate t (Some "a.test") <> None))
  in
  Hunt_unit.check "no order" (orders = []);
  Hunt_unit.check "told" (List.mem "no certificate for a.test yet, the next try is in 30 s: the database does not answer" log)

let%test_unit "a certificate that the store did not take is put there as soon as it takes one, and not ordered again" =
  let store = Cert_store.memory () and full = ref true and tries = ref 0 in
  let put key text =
    if String.ends_with ~suffix:".pem" key then (incr tries; if !full then raise (Sys_error "/certificates: No space left on device"));
    store.put key text
  in
  let orders, log =
    lives_ ~store:{ store with put } ~for_:hour ~authority:(gives_ ()) (fun t ~sleep ->
        sleep 40.;
        Hunt_unit.check "served all the while" (certificate t (Some "a.test") <> None);
        Hunt_unit.check_eq "tried at once and after half a minute" ~expected:"2" ~got:(string_of_int !tries);
        full := false)
  in
  Hunt_unit.check "one order" (times orders = [ 0. ]);
  Hunt_unit.check_eq "and once more, a minute later" ~expected:"3" ~got:(string_of_int !tries);
  Hunt_unit.check "the log says what is wrong, and with which"
    (List.mem "the certificate for a.test until 1970-04-01 could not be kept, so that a server which starts anew has to order another. The next try is in 30 s: /certificates: No space left on device" log);
  let orders, _ = lives_ ~store ~for_:1. ~authority:(refuses_ ()) (fun t ~sleep:_ -> Hunt_unit.check "there for the next server" (certificate t (Some "a.test") <> None)) in
  Hunt_unit.check "which orders none" (orders = [])

let%test_unit "whoever has a newer one than the store gives it, and an older one never takes its place" =
  let store = Cert_store.memory () and newer = given_ ~now:(10. *. days) "a.test" and older = given_ ~now:0. "a.test" in
  store.put "a.test.pem" newer;
  let looks t ~sleep =
    store.put "a.test.pem" older;
    sleep (71. *. days);
    Hunt_unit.check "what is served" (certificate t (Some "a.test") <> None)
  in
  let orders, _ = lives_ ~store ~for_:0. ~authority:(gives_ ()) looks in
  Hunt_unit.check "it goes by the newer one" (times orders = [ 70. *. days ])

let%test "nothing breaks with what is no certificate, or one for another key" =
  let one = given_ ~now:0. "a.test" and other = given_ ~now:0. "a.test" in
  let cut text = String.sub text 0 (String.length text / 2) in
  let key_of pem = List.hd (String.split_on_char 'C' pem) in
  List.for_all (fun pem -> read pem = None) [ ""; "nonsense"; cut one; key_of one; X509.Private_key.encode_pem (X509.Private_key.generate `P256) ^ other ] && read one <> None
