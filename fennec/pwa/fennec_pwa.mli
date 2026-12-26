(** An app that can be installed and opens without a connection: its manifest, its service worker, and what stands of them in the head of each page
    are made from this one declaration.

    {[ let pwa = Fennec.Pwa.v "Fennec Site" ~theme_color:"#0f172a" ~icons:[ Fennec.Pwa.icon ~sizes:"512x512" "/icon-512.png" ]

       let () = Fennec.serve [ Fennec.endpoint "web" ~pwa [ Routes.web ] ] ]}

    The worker keeps the scripts, the stylesheets and the icons, and gets all of them anew with a release in which one has changed. A page comes from
    the server, and without a connection it is the last one that was seen, with the data that it had. A new version waits until the visitor wants it:
    {!Pwa_client.update_available} says so, and {!Pwa_client.apply_update} takes it. *)

(** One manifest icon. *)
type icon

(** [icon ?mime ~sizes src] — e.g. [icon ~sizes:"512x512" "/icon-512.png"] (mime defaults to png). *)
val icon : ?mime:string -> sizes:string -> string -> icon

(** A PWA declaration for one app. *)
type t

(** [v ?short_name ?scope ?start_url ?display ?theme_color ?background_color ~icons name] — [scope]
    is the app's mount path (normalized to a trailing ["/"]; it is also the manifest scope and where
    [manifest.webmanifest] / [sw.js] are served); [start_url] defaults to [scope]; [display]
    defaults to ["standalone"]. *)
val v :
  ?short_name:string ->
  ?scope:string ->
  ?start_url:string ->
  ?display:string ->
  ?theme_color:string ->
  ?background_color:string ->
  icons:icon list ->
  string ->
  t

(**/**)

(* for [Fennec.endpoint] *)

val manifest : t -> string
val service_worker : t -> is_dev:bool -> version:string -> precache:string list -> string

(* what stands in the head of each page *)
val head_html : t -> string

(* [<scope>manifest.webmanifest] and [<scope>sw.js]. [file] is what is at a path, and of [precache] the worker keeps what is there *)
val paw : t -> is_dev:bool -> file:(string -> string option) -> precache:string list -> Paw.t
