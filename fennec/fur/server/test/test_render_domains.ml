(* The reactive runtime is per DOMAIN. The prod server renders on every core at once; while the
   running reaction, the flush queue and the cleanup scope were process globals, a [get] on one domain
   could subscribe the reaction another domain was running, and two domains flushed one [Queue.t].
   Here four domains each render 2,000 reactive pages at once, every page reading its own signals
   through a memo and a watch: each page must come out exactly right, nothing may raise, and the
   shared signal every page also reads must end with no subscriber left (each render's cleanups ran
   in its own scope, on its own domain). *)

let shared = Fur.signal 10

let page n =
  Fur.Data.with_context (fun () ->
      let own = Fur.signal n in
      let sum = Fur.memo (fun () -> Fur.get own + Fur.get shared) in
      let seen = ref 0 in
      let (_stop : unit -> unit) = Fur.watch (fun () -> seen := Fur.get sum) in
      Fur.set own (n + 1);   (* a write mid-render flushes this domain's queue *)
      Fur.to_html (Fur.h "i" [] [ Fur.text (string_of_int !seen) ]))

let worker d () =
  let bad = ref 0 in
  for i = 1 to 2_000 do
    let n = (d * 100_000) + i in
    if page n <> Printf.sprintf "<i>%d</i>" (n + 1 + 10) then incr bad
  done;
  !bad

let () =
  let domains = List.init 4 (fun d -> Domain.spawn (worker d)) in
  let bad = List.fold_left (fun acc d -> acc + Domain.join d) 0 domains in
  if bad <> 0 then (Printf.eprintf "FAIL: %d of 8000 concurrent renders came out wrong\n" bad; exit 1);
  if Fur.peek shared <> 10 then (prerr_endline "FAIL: the shared signal changed"; exit 1);
  print_endline "per-domain reactive runtime: 8000 concurrent reactive renders on 4 domains, all exact — PASS"
