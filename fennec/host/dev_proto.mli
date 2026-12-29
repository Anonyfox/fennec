(** What the [fennec] command and the server that it has started say to each other: variables that one sets, lines that the other one
    prints, and a status. Both sides take the words from here.

    {[
      let banner line =
        match Dev_proto.parse_urls_line line with
        | Some named -> List.iter (fun (name, url) -> Printf.printf "%s is at %s\n" name url) named
        | None -> Option.iter (Printf.printf "port %d is in use\n") (Dev_proto.parse_port_busy line)
    ]} *)

(** {1 Environment the CLI sets for the server} *)

(** [FENNEC_ENV]: ["development"] or ["production"]. {!Paw.Setting.is_dev} says what holds without it. *)
val env_mode : string

(** [FENNEC_LIVERELOAD] — path of the dev control unix socket. *)
val env_livereload : string

(** [FENNEC_DEV_HOLD_RELOAD] — set (["1"]) on a server [fennec dev] starts while the build is still
    finishing the client bundles: the server answers at once, but holds its livereload greeting (the
    boot id that makes a browser reload) until the CLI sends {!release_frame} — so no browser reloads
    onto a bundle that is still being written. *)
val env_hold_reload : string

val env_dev_state : string
(** [FENNEC_DEV_STATE]: what {!Livereload} calls the state of the app that this server shows. *)

val patch_frame : string
(** The control-socket line that begins with this names a file with a {!Livereload_page} patch. *)

(** The control-socket line that releases a held livereload greeting (see {!env_hold_reload}). *)
val release_frame : string

(** [FENNEC_DEV_PARENT] — supervisor pid; the server self-exits when it changes. *)
val env_dev_parent : string

(** [FENNEC_DEV_UI] — ["1"] asks the server to report its URLs for the CLI banner. *)
val env_dev_ui : string

(** [FENNEC_DEV_LIVERELOAD] — ["0"] serves the dev root but suppresses livereload. *)
val env_dev_livereload : string

(** [FENNEC_ESBUILD_WORKER] — path of the warm esbuild worker socket. *)
val env_web_root : string
(** Where what is served as a file lies, said to a server that is no program of its own. *)

val env_esbuild_worker : string

(** [FENNEC_CONSOLE] — ["1"] turns the server into a pure console: boot the runtime + the eval engine,
    no HTTP listener. The user's [server.ml] is unchanged; [fennec console] sets this. *)
val env_console : string

(** [FENNEC_CONSOLE_SOCK] — path of the console eval unix socket the in-server engine listens on (dev
    only). With none, the engine stays idle (no console). Set by [fennec dev] / [fennec console]. *)
val env_console_sock : string

(** [FENNEC_CONSOLE_INTERFACES] — the folders, parted by colons, with the compiled interfaces of what the console is linked
    from: what a phrase may name. Set by whoever starts it, who asks dune. *)
val env_console_interfaces : string

(** [FENNEC_PORT] — the base port: dev allocates its block from here, prod listens on it. *)
val env_port : string

(** [FENNEC_HOST] — the address to listen at; unset it is this machine's own one in development, and every one in production.
    See {!Paw.Listener}. *)
val env_host : string

(** [FENNEC_HTTP_PORT] — beside https the port of plain HTTP, whose visitors are sent on; unset it is 80. See {!Paw.Https}. *)
val env_http_port : string

(** [FENNEC_PARALLELISM] — optional worker-domain (per-core) count; auto by default. *)
val env_parallelism : string

(** [FENNEC_LISTEN_FDS] — [port=fd,…]: listening sockets [fennec dev] holds across server restarts
    and hands to each new server (dev only), so a connection made during a restart waits in the
    kernel's backlog instead of being refused. A port is there once for each address. Encoded with
    {!encode_listen_fds}. *)
val env_listen_fds : string

(** The value of {!env_listen_fds} for these [(port, fd)] pairs. *)
val encode_listen_fds : (int * int) list -> string

(** The [(port, fd)] pairs; malformed entries are skipped (the server binds that port itself). *)
val parse_listen_fds : string -> (int * int) list

(** [HUNT_URL] — the per-suite target URL [fennec test] sets so each suite hits its own
    isolated instance. The name is hunt's ([Hunt.App.env_url]). *)
val env_test_url : string

(** [HUNT_ENDPOINTS] — the per-suite [name=url …] map of the app's forced endpoint ports,
    so a suite can address an endpoint by name instead of splicing a virtual host. Encoded with
    {!encode_endpoints}. The name is hunt's ([Hunt.App.env_endpoints]). *)
val env_test_endpoints : string

(** The System-cut harness contract: [fennec test system] SETS these, a System suite READS them
    (via [Fennec_e2e]). *)

val env_test_bin : string        (** [FENNEC_BIN] — the fennec binary under test *)
val env_test_app_dir : string    (** [FENNEC_APP_DIR] — the project to run [fennec dev] in *)
val env_test_server_bc : string  (** [FENNEC_SERVER_BC] — the built server bytecode *)
val env_test_root : string       (** [FENNEC_ROOT] — the dune workspace root *)

(** [FENNEC_TEST=1] — this is an instance of [fennec test]: [Fennec.is_test] says so to the app, and passwords are hashed quickly instead of
    slowly, since the accounts are made up and gone with it. A production build ignores it. *)
val env_test : string

(** {1 Exit code} *)

(** Distinct exit code the server uses on [EADDRINUSE], so the supervisor self-heals a port
    conflict (reclaim/name the holder) instead of treating it as a generic crash. *)
val port_in_use_exit : int

(** {1 What the server prints} *)

(** The fixed prefix that starts a URL report line (the server prints this before the name=url list). *)
val urls_prefix : string

(** The fixed prefix that starts a port-conflict line (the server prints this before the busy port number). *)
val port_busy_prefix : string

(** Prefix of the server's own human chatter; the CLI suppresses such lines (its UI says it better). *)
val chatter_prefix : string

(** Prefix of a structured per-request access line (["[fennec:http] {json}"]), emitted under
    [FENNEC_DEV_UI] for the supervisor's pretty HTTP view. Shares the ["[fennec"] stem with
    {!chatter_prefix} but diverges at [':'], so [starts_with line chatter_prefix] is [false] for an
    http line — the supervisor must try {!parse_http_line} BEFORE the chatter fallthrough. *)
val http_prefix : string

(** [(name, url)] pairs rendered as space-separated ["name=url"] tokens — the shared payload of
    {!urls_line} (the stderr report) and {!env_test_endpoints} (the suite variable). *)
val encode_endpoints : (string * string) list -> string

(** The dev-URL report the server prints (after a successful bind) for the CLI's banner: a list of
    [(endpoint name, url)] pairs rendered as ["name=url"] tokens ({!encode_endpoints}), prefixed. *)
val urls_line : (string * string) list -> string

(** [Some named] iff [line] is a URL report; [None] otherwise. Inverse of {!urls_line}. *)
val parse_urls_line : string -> (string * string) list option

(** The port-conflict line the server prints before exiting {!port_in_use_exit}. *)
val port_busy_line : int -> string

(** [Some port] iff [line] is a port-conflict report; [None] otherwise. Inverse of {!port_busy_line}. *)
val parse_port_busy : string -> int option

(** The structured access line for one finished request (["[fennec:http] {compact-json}"]); the
    payload is {!Paw.Access.to_compact_json}. *)
val http_line : Paw.Access.t -> string

(** [Some event] iff [line] is a structured access line; [None] otherwise. Inverse of {!http_line}. *)
val parse_http_line : string -> Paw.Access.t option

(** [starts_with s prefix] — prefix test, exposed for the CLI's line classifier. *)
val starts_with : string -> string -> bool
