(* The collection write/read seam — the isomorphic backend behind a model's generated [create] / [save]
   / [delete] / [find_one] / [where] / [all] / [count] (the Meteor-style methods [@@deriving collection]
   puts on the module). It is the exact sibling of the reactive-read seam [Ddp_client]: an installable
   ref the SERVER fills with the real backend at boot ([Fennec_pulse_app] does it), while the client side
   is a stub. A client writes through a DDP method, never a collection directly, so these are never
   called client-side — and are dead-code-eliminated there when they aren't. Isomorphic: this module is
   plain OCaml over [Def]/[Filter], links into both the native binary and the JS bundle, and holds its
   own ref per build. *)

(* one read shape for every one-shot read verb: where/find_one/all are this query with defaults *)
type query = { where : Filter.t list; sort : Sort.t option; skip : int option; limit : int option }

type backend = {
  create : 'a. 'a Def.t -> 'a -> 'a;
  save : 'a. 'a Def.t -> 'a -> 'a;
  delete : 'a. 'a Def.t -> 'a -> unit;
  read : 'a. 'a Def.t -> query -> 'a list;
  count : 'a. 'a Def.t -> Filter.t list -> int;
}

let _backend : backend option ref = ref None
let install (b : backend) = _backend := Some b

let backend () =
  match !_backend with
  | Some b -> b
  | None ->
      failwith
        "Fennec: a collection write/read ran with no backend installed. On a CLIENT that is by design \
         (data changes through a method, never the collection directly). On a SERVER it means the data \
         facade never linked: reference it for real — any Fennec_pulse_app value does it (serve_ddp, \
         publish, …), or call Fennec_pulse_app.install () once when you use none of them (a pure JSON \
         API). A module alias alone does not link it."

let create def v = (backend ()).create def v
let save def v = (backend ()).save def v
let delete def v = (backend ()).delete def v
let where def ?sort ?skip ?limit sel = (backend ()).read def { where = sel; sort; skip; limit }
let find_one def ?sort sel = match (backend ()).read def { where = sel; sort; skip = None; limit = Some 1 } with x :: _ -> Some x | [] -> None
let all def ?sort ?skip ?limit () = (backend ()).read def { where = []; sort; skip; limit }
let count def sel = (backend ()).count def sel

(* The ambient sim for a method's OPTIMISTIC SLOT. While a stub runs on the client, [with_sim] binds the
   call's [sim_writes] here; the browser-installed backend reads it (via [current_sim]) so the very same
   model verbs the handler uses — [Task.create …] — predict against the local cache instead of the
   (absent) server backend. No new surface for the author. Server-side this stays [None] and is never
   consulted (the real backend ignores it); the client never runs these verbs outside a stub. *)
let _sim : Method.sim_writes option ref = ref None
let current_sim () = !_sim

let with_sim (w : Method.sim_writes) (f : unit -> 'a) : 'a =
  let prev = !_sim in
  _sim := Some w;
  Fun.protect ~finally:(fun () -> _sim := prev) f
