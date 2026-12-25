(** How a value becomes JSON and comes back. Fur has no library for JSON; whichever a program uses fits in here:

    {@ocaml skip[
      let json = { Fur.Json.write = (fun fox -> Yojson.Safe.to_string (fox_to_yojson fox)); read = (fun s -> fox_of_yojson (Yojson.Safe.from_string s)) }
    ]}

    [read] gets what a server has written, or what somebody has sent in its place, so it says [Error] and does not raise. *)
type 'a t = { write : 'a -> string; read : string -> ('a, string) result }

(** Nothing: [null]. *)
val unit : unit t
