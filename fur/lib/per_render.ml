(* One value for each render: the page of a request on a server, the page that is open in a browser. A key carries its type, and no two are
   the same, so the cast is sound. *)

module Platform = Fur_platform

type 'a key = string

let next = Atomic.make 0
let key () = "local:" ^ string_of_int (Atomic.fetch_and_add next 1)
let get (k : 'a key) : 'a option = Option.map Obj.obj (Platform.slot_get k)
let set (k : 'a key) (v : 'a) = Platform.slot_set k (Obj.repr v)
let get_or k make = match get k with Some v -> v | None -> let v = make () in set k v; v
