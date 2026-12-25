(* An app that is mounted at a base: its shell, its router, its document. The generator writes a list of these, and it is the one
   description of what runs where: a server picks by the path of the request, a browser by its address. *)

type t = {
  base : string;
  root : unit -> unit -> Markup.vnode;  (* the layout of the app *)
  router : Router.t;
  document : Doc.ctx -> Markup.vnode;
  app : string;  (* web/apps/<app>, whose bundle is at /_apps/<app>/main.js *)
  static : bool;  (* no bundle of its own, only islands *)
}

let script m = if m.static || m.app = "" then "" else "/_apps/" ^ m.app ^ "/main.js"

let of_path mounts path =
  let path = Paw_path.plain path in
  List.fold_left
    (fun best m ->
      match best with
      | Some b when String.length b.base >= String.length m.base -> best
      | _ -> if Paw_path.covers m.base path then Some m else best)
    None mounts
