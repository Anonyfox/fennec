(* What people see of all the files here; {!Fur} says what it is. *)

module Time = Time
module Url = Url
module Json = Json

include Reactive
include Event
module Browser = Browser

include Markup
include Props

module Head = Head
module Per_render = Per_render
module Data = Data
module Csrf = Csrf

let csrf_field = Csrf.field

module Matcher = Matcher

exception Missing
exception Forbidden of string
exception Invalid of { field : string option; reason : string }

module Router = Router

(* what the app of this render says, without naming it *)
let p fmt = Router.path (Router.current ()) fmt
let ext = Router.ext
let href name args = Router.href (Router.current ()) name args
let param = Router.param
let param_or = Router.param_or
let query_params () = Router.query_params (Router.current ())
let query name = List.assoc_opt name (query_params ())
let pathname () = let r = Router.current () in Router.absolutize (Router.base r) (Router.current_path r)
let navigate = Router.navigate
let sync_path = Router.sync_path
let outlet () = Router.outlet (Router.current ())
let not_found = Router.mark_not_found

module Flash = Flash

let flash = Flash.(current notice)
let alert = Flash.(current alert)

module Island = Island
module Doc = Doc
module Mount = Mount

module type BACKEND = Reconcile.BACKEND

module Reconcile = Reconcile.Make

let now = Fur_platform.now
