(* The one-line message a redirect carried to the page it lands on ("Saved"). Rails' rule —
   it is for exactly the next page, whichever renders it: the server takes it out of the session on
   first read (and seeds it for the browser); the browser shows it until the first navigation away. *)
(* Two slots, Rails' pair: the notice ([flash]: "Saved") and the alert ([alert]: what went wrong) — each
   its own session key on the server, its own seed key for the browser. *)

open Reactive

let seed_key = "__fur_flash"
let alert_seed_key = "__fur_alert"

(* the server seam: take the named slot ("flash" | "alert") out of the request's session *)
let provider : (string -> string option) ref = ref (fun _ -> None)
let set_provider f = provider := f

type slot = { session_key : string; seed : string; mutable kept : (string * string) option; mutable taken : bool }

let slot session_key seed = { session_key; seed; kept = None; taken = false }

let current s () =
  if !is_browser then begin
    if not s.taken then (
      s.taken <- true;
      match Data.take_seed s.seed with
      | Some m -> s.kept <- Some (m, Router.current_path (Router.current ()))
      | None -> ());
    match s.kept with
    | Some (m, at) -> if Router.current_path (Router.current ()) = at then Some m else (s.kept <- None; None)
    | None -> None
  end
  else
    match Hashtbl.find_opt (Data.seed_table ()) s.seed with
    | Some m -> Some m
    | None -> (
      match !provider s.session_key with
      | Some m -> Data.put_seed s.seed m; Some m
      | None -> None)

let notice = slot "flash" seed_key
let alert = slot "alert" alert_seed_key
