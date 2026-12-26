(* Sandpaw Coffee. All of it is in web/apps/sandpaw/. *)

let () = Fennec.serve [ Fennec.endpoint "main" [ Routes.sandpaw ] ]
