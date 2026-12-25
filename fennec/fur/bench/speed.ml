open Pages

let measure name page =
  let once () = ignore (Sys.opaque_identity (to_html_of page)) in
  let size = String.length (to_html_of page) in
  let times = ref 1 in
  let took n = let t = Unix.gettimeofday () in for _ = 1 to n do once () done; Unix.gettimeofday () -. t in
  while took !times < 0.05 do times := !times * 2 done;
  let best = List.fold_left min infinity (List.init 9 (fun _ -> took !times /. float !times)) in
  let before = Gc.minor_words () in
  once ();
  Printf.printf "%-8s %7d bytes  %8.1f µs  %7.0f MB/s  %8.0f words\n%!" name size (best *. 1e6) (float size /. best /. 1e6) (Gc.minor_words () -. before)

let () =
  Gc.set { (Gc.get ()) with minor_heap_size = 1_000_000 } (* as a server has it for each core *);
  if Array.mem "loop" Sys.argv then while true do ignore (Sys.opaque_identity (to_html_of (Table.make ~n:1000))) done;
  measure "feed" (Feed.make ~n:200);
  measure "table" (Table.make ~n:1000);
  measure "prose" (Prose.make ~n:40)
