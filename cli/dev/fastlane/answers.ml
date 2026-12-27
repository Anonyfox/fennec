(* See answers.mli. *)

let path_in ~dir = Filename.concat dir "answers.jsonl"
let largest = 512 * 1024 (* bytes; then rotated to answers.jsonl.1 — bounded forever *)
let last = 500 (* the summary reads the most recent answers only *)

let record ~dir ~harness ~tool ~kind ~outcome ~ms =
  try
    let path = path_in ~dir in
    (match (Unix.stat path).Unix.st_size with n when n > largest -> Unix.rename path (path ^ ".1") | _ -> () | exception _ -> ());
    Journal.append_line path
      (Printf.sprintf {|{"ts":%.3f,"harness":%s,"tool":%s,"kind":"%s","outcome":"%s","ms":%.1f}|} (Unix.gettimeofday ())
         (Journal.json_escape harness) (Journal.json_escape tool) kind outcome ms)
  with _ -> () (* measurement must never break the hook *)

let percentile p sorted =
  let n = Array.length sorted in
  sorted.(min (n - 1) (int_of_float (Float.round (p *. float_of_int (n - 1)))))

let%test "percentile picks the nearest rank" =
  let a = [| 1.; 2.; 3.; 4.; 5.; 6.; 7.; 8.; 9.; 10. |] in
  percentile 0.5 a = 6. && percentile 0.9 a = 9. && percentile 0.5 [| 7. |] = 7.

(* "answers=N" then one line per kind.outcome: count + p50/p90 latency *)
let summary ~dir =
  let path = path_in ~dir in
  if not (Sys.file_exists path) then ""
  else
    let lines = try In_channel.with_open_text path In_channel.input_lines with _ -> [] in
    let n_all = List.length lines in
    let lines = List.filteri (fun i _ -> i >= n_all - last) lines in
    let rows =
      List.filter_map (fun line ->
          match Yojson.Safe.from_string line with
          | `Assoc fs -> (
            match (List.assoc_opt "kind" fs, List.assoc_opt "outcome" fs, List.assoc_opt "ms" fs) with
            | Some (`String k), Some (`String o), Some ((`Float _ | `Int _) as m) ->
              Some (k ^ "." ^ o, match m with `Float f -> f | `Int i -> float_of_int i | _ -> 0.)
            | _ -> None)
          | _ -> None
          | exception _ -> None)
        lines
    in
    if rows = [] then ""
    else
      let keys = List.sort_uniq compare (List.map fst rows) in
      Printf.sprintf "answers=%d\n" (List.length rows)
      ^ String.concat ""
          (List.map (fun k ->
               let ms = Array.of_list (List.filter_map (fun (k', m) -> if k' = k then Some m else None) rows) in
               Array.sort compare ms;
               Printf.sprintf "answer.%s=n=%d p50=%.0fms p90=%.0fms\n" k (Array.length ms) (percentile 0.5 ms) (percentile 0.9 ms))
             keys)
