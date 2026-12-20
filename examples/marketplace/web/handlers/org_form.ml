(* The org profile an employer edits. [website] must be an http(s) URL (or empty) — it is rendered as a
   link on the public page, so a "javascript:" URL must never get in (checked in [submit]). *)
type t = {
  name : string; [@trim] [@non_empty] [@max_len 80]
  about : string; [@trim] [@max_len 2000]
  website : string; [@trim] [@max_len 200]
  contact : string; [@trim] [@non_empty] [@email] [@max_len 120]
}
[@@deriving model]

let web_url s =
  s = ""
  || (String.starts_with ~prefix:"https://" (String.lowercase_ascii s) || String.starts_with ~prefix:"http://" (String.lowercase_ascii s))
     && not (String.exists (fun c -> c = ' ' || c = '"' || c = '<' || c = '>') s)

let%test "only http(s) links get onto the public page" =
  web_url "" && web_url "https://oasis.example" && web_url "HTTP://x.example"
  && (not (web_url "javascript:alert(1)")) && (not (web_url "https://x.example\"onmouseover=x")) && not (web_url "ftp://x")
