(* See target.mli *)

module App = Fennec_dev.App
module Build_dir = Fennec_dev.Build_dir

type t = { root : string; name : string; home : string; exe_target : string; built_exe : string; assets_ml : string; webroot : string }

let name = "server"

(* a mistake here would aim all the rest at something old, or at nothing *)
let of_app (app : App.t) =
  let built leaf = Filename.concat (Filename.concat (Build_dir.release_context_dir ~root:app.root) app.folder) leaf in
  { root = app.root; name; home = app.home; exe_target = Filename.concat app.folder (name ^ ".exe"); built_exe = built (name ^ ".exe");
    assets_ml = built "assets.ml"; webroot = Fennec_host.Built.web_root ~name:"webroot" (built name) }

let%test "all of it is in the release's own build folder, and the web root in what is built there for the browser" =
  of_app { root = "/ws"; folder = "a/b"; home = "/ws/a/b" }
  = { root = "/ws"; name = "server"; home = "/ws/a/b"; exe_target = "a/b/server.exe"; built_exe = "/ws/_build/release.noindex/default/a/b/server.exe";
      assets_ml = "/ws/_build/release.noindex/default/a/b/assets.ml"; webroot = "/ws/_build/release.noindex/browser/a/b/webroot" }

let resolve () = Result.map of_app (App.find ())
