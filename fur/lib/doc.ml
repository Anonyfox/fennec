(* The document around a page. *)

open Markup

type ctx = { head : string; lang : string; data : string; body : string; styles : string; script : string }

(* What the components have said while [body] was rendered, so it is called after that and in the same context. A page that boots
   nothing by itself boots the islands on it, if it has any. *)
let around ?(head = "") ?(styles = "") ?(script = "") body =
  let script = if script = "" && Island.used () then Island.script else script in
  { head = Head.to_ssr () ^ head; lang = Option.value (Head.resolved_lang ()) ~default:""; body; styles; script;
    data = (if script = "" then "" else Data.to_script ()) }

let head c = raw c.head
let lang ?(default = "en") c = if c.lang = "" then default else c.lang
let styles c = raw c.styles
let outlet c = raw c.body

let scripts c =
  if c.script = "" then raw "" else raw (String.concat "" [ "<script>"; c.data; "</script><script src=\""; c.script; "\" defer></script>" ])
