let paragraphs text = String.split_on_char '\n' text |> List.map String.trim |> List.filter (( <> ) "")

(* how long something has waited *)
let waited ~now since =
  let hours = int_of_float ((now -. since) /. 3600.) in
  if hours < 1 then "just now" else if hours < 48 then Printf.sprintf "%d h" hours else Printf.sprintf "%d d" (hours / 24)

let%test "a wait is told in hours, and after two days in days" =
  let waited hours = waited ~now:(hours *. 3600.) 0. in
  waited 0.5 = "just now" && waited 47. = "47 h" && waited 49. = "2 d"
