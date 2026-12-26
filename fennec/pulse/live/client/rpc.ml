(* RPC method declaration — the isomorphic seam behind web/methods/. A method file declares its wire
   contract (args/result) + an optional optimistic client stub + a server handler in ONE place; this
   combinator fuses them. The decl + stub are isomorphic (linked into client bundles AND the server); the
   ~server handler runs server-side only — registered through a settable seam the server installs at boot
   (exactly like Coll_writer), and stripped from the client build by the fur ppx so no server logic ships.
   A client invokes the method with [Pulse.call]. *)

(* the context a handler receives — an isomorphic mirror of the server's invocation. The client never
   constructs one; the type only needs to resolve so a ~server handler type-checks on the server build. *)
type invocation = {
  user_id : string option;
  remote_ip : string option;
  is_simulation : bool;
  login_session : string option;
  set_user_id : ?login_session:string -> string option -> unit;
}

(* the AMBIENT caller — a server seam (like {!install}). A method, or its [access], reads its
   caller with NO [inv] parameter: [Rpc.user_id ()] is Meteor's [this.userId]. The server facade installs a
   reader over the invocation it binds (fiber-local) around each handler; the client — which never runs a
   ~server body — keeps the default [None]. Isomorphic, so the accessor resolves in a dual-compiled method
   file. *)
let _ctx_user_id : (unit -> string option) ref = ref (fun () -> None)
let _ctx_remote_ip : (unit -> string option) ref = ref (fun () -> None)
let _ctx_charge : (name:string -> burst:int -> per_second:float -> bool) ref = ref (fun ~name:_ ~burst:_ ~per_second:_ -> true)
let install_context ~user_id ~remote_ip ~charge = _ctx_user_id := user_id; _ctx_remote_ip := remote_ip; _ctx_charge := charge
let user_id () = !_ctx_user_id ()
let remote_ip () = !_ctx_remote_ip ()
let charge ~name ~burst ~per_second = !_ctx_charge ~name ~burst ~per_second

(* the deny channel: a guard/handler raises [Forbidden]; the server (fennec.pulse.server) translates it
   into a DDP method error (403) so the client sees a clean rejection. Declared here — beside the caller
   context it guards — and isomorphic (an exn compiles into the client build too, though the client never
   runs a ~server handler). *)
let answering : (string -> Bson.t list -> Bson.t) option ref = ref None

exception Forbidden = Fur.Forbidden
exception Missing = Fur.Missing
exception Invalid = Fur.Invalid

let forbidden ?(reason = "not authorized") () = raise (Forbidden reason)
let not_found () = raise Missing
let invalid ?field reason = raise (Invalid { field; reason })

(* the install seam: the server provides the real registrar (R.handle, bridged); the client leaves it
   None (a no-op). A first-class-polymorphic field so one install covers every method's types. *)
type registrar = { reg : 'a 'r. ('a, 'r) Method.t -> (invocation -> 'a -> 'r) -> unit }

let _registrar : registrar option ref = ref None

(* a method file's module-init can run BEFORE the server installs the registrar (it doesn't depend on
   Fennec_pulse_app), so a registration that arrives early is buffered and flushed on install. The client
   never installs (and strips ~server anyway), so its buffer just stays put — harmless. *)
let _pending : (registrar -> unit) list ref = ref []

let _register m h =
  match !_registrar with Some r -> r.reg m h | None -> _pending := (fun r -> r.reg m h) :: !_pending

let install (r : registrar) =
  _registrar := Some r;
  List.iter (fun f -> f r) (List.rev !_pending);
  _pending := []

(* the combinator: define the method (decl + stub, isomorphic) and — when a ~server handler is given (the
   server build; the client build has it stripped) — register it. Returns the [Method.t]; call it with
   [Pulse.call]. A handler that arrives in a browser stands in the bundle, readable for everybody, so it is
   no quiet no-op there. *)
let method_ name ~args ~result ?stub ?server () =
  let m = Method.define ?stub name ~args ~result in
  (match (server, Sys.backend_type) with
  | None, _ -> ()
  | Some _, Other _ ->
      failwith
        ("fennec: the handler of the method \"" ^ name ^ "\" is in the browser's bundle, with everything it uses. Declare the \
          method in web/methods/" ^ name ^ ".ml: the browser's copy of such a file is made without the handler")
  | Some h, _ -> _register m h);
  m
