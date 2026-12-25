(* A form in ANY page — a static one, a handler, a hydrated SPA — carries the token
   the same way. On the server the provider (installed by whoever serves the pages)
   mints the token and puts it in this render's data seed; the browser reads it back from the seed (and
   keeps it: a later client-side render of the same form needs it again). Only a page that renders a
   field mints one, so pages without forms never start a session. *)

open Reactive
open Markup

let field_name = "_csrf_token"
let seed_key = "__fur_csrf"
let provider : (unit -> string option) ref = ref (fun () -> None)
let set_provider f = provider := f
let kept : string option ref = ref None  (* browser only: the token the page was served with *)

let token () =
  if !is_browser then (
    (match Data.take_seed seed_key with Some t -> kept := Some t | None -> ());
    !kept)
  else
    match !provider () with
    | Some t -> Data.put_seed seed_key t; Some t
    | None -> None

let field () =
  match token () with
  | Some t -> h "input" [ attr "type" "hidden"; attr "name" field_name; attr "value" t ] []
  | None -> text ""
