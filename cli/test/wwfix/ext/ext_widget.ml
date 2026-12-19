(* Top-level runs at Dynlink-load time: it can only print if the installed [str] archive was loaded first. *)
let () = Printf.printf "ok WW ext %s\n%!" (Str.global_replace (Str.regexp "a") "o" "banana")
