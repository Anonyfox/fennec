(* asked while the program is still put together, so a word that it does not know is told here *)
let is_dev = try Paw.Setting.is_dev () with Invalid_argument why -> Printf.eprintf "fennec: %s\n%!" why; exit 1

let embedded : (string -> string option) ref = ref (fun _ -> None)
let embed lookup = embedded := lookup
let said () = match Sys.getenv_opt Fennec_host.Dev_proto.env_web_root with Some folder when folder <> "" -> Some folder | _ -> None
let folder () = Option.value (said ()) ~default:(Fennec_host.Built.web_root ~name:"webroot" Sys.executable_name)

(* A release that is started as in development, to try it, has its files in itself all the same *)
let is_on_disk = lazy (is_dev && (said () <> None || Sys.file_exists (folder ())))

let read ~on_disk path =
  Option.bind (Paw.Static.key path) @@ fun key ->
  if not on_disk then !embedded key
  else match In_channel.with_open_bin (Filename.concat (folder ()) key) In_channel.input_all with text -> Some text | exception Sys_error _ -> None

let file path = read ~on_disk:(Lazy.force is_on_disk) path

let%test "a file is found by its path, as the browser asks for it" =
  let was = !embedded in
  Fun.protect ~finally:(fun () -> embed was) @@ fun () ->
  embed (function "_apps/den/main.js" -> Some "js" | _ -> None);
  read ~on_disk:false "/_apps/den/main.js" = Some "js" && read ~on_disk:false "/_apps/den/main.css" = None && read ~on_disk:false "/../etc" = None

let paw () : Paw.t =
  if not (Lazy.force is_on_disk) then Paw.Static.make (Embedded ("webroot", fun key -> !embedded key))
  else
    let root = folder () in
    let serve = Paw.Static.make ~cache_control:"no-cache" (Dir root) in
    fun conn ->
      if Paw.Conn.path conn <> "/" then Option.iter (Dev_assets.await ~sleep:Eio_unix.sleep ~root) (Paw.Static.key (Paw.Conn.path conn));
      serve conn
