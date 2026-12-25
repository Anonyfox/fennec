type 'a t = { write : 'a -> string; read : string -> ('a, string) result }

let unit = { write = (fun () -> "null"); read = (fun _ -> Ok ()) }
