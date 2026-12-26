(* What the browser keeps, for the data of an app that works offline. It is SYNCHRONOUS on purpose: what is restored is there at an
   exact point of the start and of a subscription, so there is no race to reason about. A browser gives an app about 5 MB of it, enough
   for what it is subscribed to and what it has not sent yet. Whatever fails, with a full store or in a private window, does nothing:
   an app never stops because of it. *)

module Store (At : sig
  val name : string
end) =
struct
  open Fur_js

  let ask f otherwise = try f (get window At.name) with _ -> otherwise
  let get key = ask (fun store -> Option.map to_text (there (call store "getItem" [| text key |]))) None
  let put key value = ask (fun store -> ignore (call store "setItem" [| text key; text value |])) ()
  let remove key = ask (fun store -> ignore (call store "removeItem" [| text key |])) ()
  let keys () = ask (fun store -> List.filter_map (fun i -> Option.map to_text (there (call store "key" [| number (float_of_int i) |]))) (List.init (int_of_float (to_number (Fur_js.get store "length"))) Fun.id)) []
end

(* for all pages of the app, and until somebody takes it away *)
module Page = Store (struct let name = "localStorage" end)

(* for this tab, also when it loads the page again *)
module Tab = Store (struct let name = "sessionStorage" end)

let under ns = "fennec:" ^ ns ^ ":"
let get ~ns key = Page.get (under ns ^ key)
let put ~ns key value = Page.put (under ns ^ key) value
let del ~ns key = Page.remove (under ns ^ key)

(* all of it, when somebody else logs in: nobody gets to see what was there for another one *)
let purge ~ns = List.iter (fun key -> if String.starts_with ~prefix:(under ns) key then Page.remove key) (Page.keys ())
