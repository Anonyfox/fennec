(* URLs built and read the same way on the server and in the browser: no JS. *)

let encode = Paw_path.encode

(* a query string is a text: for bytes that are no letter stands U+FFFD, as with a browser's own URLSearchParams *)
let decode s = Paw_path.(utf_8 (decode ~plus:' ' s))

let query pairs =
  List.filter_map (fun (k, v) -> if v = "" then None else Some (encode k ^ "=" ^ encode v)) pairs |> String.concat "&"

let with_query path pairs = match query pairs with "" -> path | q -> path ^ "?" ^ q

let parse q =
  String.split_on_char '&' q
  |> List.filter_map (fun kv ->
         if kv = "" then None
         else
           match String.index_opt kv '=' with
           | None -> Some (decode kv, "")
           | Some i -> Some (decode (String.sub kv 0 i), decode (String.sub kv (i + 1) (String.length kv - i - 1))))
