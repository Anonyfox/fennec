(* asked while the program is still put together, so a word that it does not know is told here *)
let is_dev = try Paw.Setting.is_dev () with Invalid_argument why -> Printf.eprintf "fennec: %s\n%!" why; exit 1

let embedded : (string -> string option) ref = ref (fun _ -> None)
let embed lookup = embedded := lookup
let folder () = match Sys.getenv_opt Fennec_host.Dev_proto.env_web_root with Some folder when folder <> "" -> folder | _ -> Fennec_host.Built.web_root ~name:"webroot" Sys.executable_name

let read ~is_dev path =
  Option.bind (Paw.Static.key path) @@ fun key ->
  if not is_dev then !embedded key
  else match In_channel.with_open_bin (Filename.concat (folder ()) key) In_channel.input_all with text -> Some text | exception Sys_error _ -> None

let file = read ~is_dev

let%test "a file is found by its path, as the browser asks for it" =
  let was = !embedded in
  Fun.protect ~finally:(fun () -> embed was) @@ fun () ->
  embed (function "_apps/den/main.js" -> Some "js" | _ -> None);
  read ~is_dev:false "/_apps/den/main.js" = Some "js" && read ~is_dev:false "/_apps/den/main.css" = None && read ~is_dev:false "/../etc" = None

let paw () : Paw.t =
  if not is_dev then Paw.Static.make (Embedded ("webroot", fun key -> !embedded key))
  else
    let root = folder () in
    let serve = Paw.Static.make ~cache_control:"no-cache" (Dir root) in
    fun conn ->
      if Paw.Conn.path conn <> "/" then Option.iter (Dev_assets.await ~sleep:Eio_unix.sleep ~root) (Paw.Static.key (Paw.Conn.path conn));
      serve conn
