(* Accepting an invite asks nothing — the token is in the URL, the person is the session. *)
type t = { accept : string } [@@deriving model]
