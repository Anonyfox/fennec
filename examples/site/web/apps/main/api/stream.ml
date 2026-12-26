(* An answer that is sent while it is being made. *)
let access = public

let get ~conn () = Conn.send_chunked conn (fun emit -> List.iter emit [ "chunk-1"; "chunk-2"; "chunk-3" ])
