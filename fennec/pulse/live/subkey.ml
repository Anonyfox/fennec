(* Two subscriptions are one if the server is asked the same, so it is what the wire says that counts. *)
let key name params = name ^ "|" ^ String.concat "," (List.map Fennec_ddp.Ejson.encode params)
