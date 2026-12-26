(* One click on a trail. *)

type t = {
  id : string;
  slug : string;
  referrer : string;  (* the page it came from, "" if none is known *)
  at : string;
}
[@@deriving collection ~name:"clicks"]

let () = [%index slug]

(* What the clicks are counted by: with whole addresses, each ?id= would be a line of its own. *)
let host_of_referrer (r : string) : string =
  if r = "" then ""
  else
    let after_scheme =
      match String.index_opt r ':' with
      | Some i when i + 2 < String.length r && r.[i + 1] = '/' && r.[i + 2] = '/' ->
        String.sub r (i + 3) (String.length r - i - 3)
      | _ -> r
    in
    let stop = [ '/'; ':'; '?'; '#' ] in
    let n = String.length after_scheme in
    let rec cut i = if i >= n || List.mem after_scheme.[i] stop then i else cut (i + 1) in
    String.sub after_scheme 0 (cut 0)

let%test "an address is counted by its host" =
  host_of_referrer "https://news.example.org/item?id=42" = "news.example.org"
  && host_of_referrer "http://a.b/x" = "a.b"
let%test "also with a port, or without a scheme" =
  host_of_referrer "https://h:8080/p" = "h" && host_of_referrer "example.com/page" = "example.com"
let%test "what is no address is no mistake" =
  host_of_referrer "" = "" && host_of_referrer "://" = "" && host_of_referrer "https://" = ""
