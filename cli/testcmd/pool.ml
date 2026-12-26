let map ~jobs f xs =
  let arr = Array.of_list xs in
  let n = Array.length arr in
  if n <= 1 || jobs <= 1 then
    (* serial — explicit left-to-right so side effects run in input order (stdlib List.map
       leaves evaluation order unspecified), results returned in order *)
    List.rev (List.fold_left (fun acc x -> f x :: acc) [] xs)
  else begin
    (* one slot per input; a thread fills its own slot, so no slot is shared between threads *)
    let slots = Array.make n None in
    (* acquiring on the MAIN thread before spawning throttles creation: when [jobs] threads are
       live the main thread blocks here until one releases, so at most [jobs] run at once *)
    let sem = Semaphore.Counting.make jobs in
    let spawn i x =
      Semaphore.Counting.acquire sem;
      Thread.create
        (fun () ->
          Fun.protect
            ~finally:(fun () -> Semaphore.Counting.release sem)
            (fun () -> slots.(i) <- Some (try Ok (f x) with e -> Error e)))
        ()
    in
    let threads = Array.mapi spawn arr in
    Array.iter Thread.join threads;
    Array.to_list
      (Array.map
         (function Some (Ok r) -> r | Some (Error e) -> raise e | None -> assert false)
         slots)
  end

let%test "what each one comes to, in the order of the list, however many run at once" =
  let squares jobs = map ~jobs (fun x -> x * x) in
  squares 4 [] = [] && squares 4 [ 21 ] = [ 441 ] && squares 1 [ 1; 2; 3 ] = [ 1; 4; 9 ] && squares 3 [ 7; 6; 5; 4; 3; 2; 1 ] = [ 49; 36; 25; 16; 9; 4; 1 ]

let%test_unit "as many at once as are allowed, and no more" =
  let lock = Mutex.create () and running = ref 0 and most = ref 0 in
  let task x =
    Mutex.protect lock (fun () -> incr running; most := max !most !running);
    Thread.delay 0.002;
    Mutex.protect lock (fun () -> decr running);
    x
  in
  let all = List.init 12 Fun.id in
  Hunt_unit.check "all of them" (map ~jobs:3 task all = all && !running = 0);
  Hunt_unit.check "two or three" (!most >= 2 && !most <= 3)

let%test "an exception of one is an exception of all" =
  Hunt_unit.raised (fun () -> map ~jobs:2 (fun x -> if x = 3 then failwith "boom" else x) [ 1; 2; 3; 4 ]) = Some (Failure "boom")
