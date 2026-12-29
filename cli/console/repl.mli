(** The console REPL session — ties the line {!Editor}, the socket {!Console_client}, and a render
    {!sink} together.

    The same session drives the standalone console ({!run}, which owns the terminal) and the
    [dev --console] prompt (the supervisor feeds it keys + replies). Rendering is pluggable through the
    {!sink}, so a frontend — a terminal, the dev UI, or a future web surface — is simply a sink. *)

(** Where a session draws. Every callback renders {e above} a single prompt line pinned at the bottom. *)
type sink = {
  banner : Console_protocol.banner -> unit;  (** show the welcome context, once *)
  output : is_error:bool -> string -> unit;  (** lines above the prompt: what the app prints, an eval's result or error *)
  prompt : string -> cursor:int -> unit;  (** (re)draw the input line ([prompt ^ buffer]); cursor at byte [cursor] *)
  commit : unit -> unit;  (** freeze the on-screen prompt line into scrollback (on submit) *)
  notice : string -> unit;  (** a one-off line (completion list / info), above the prompt *)
}

(** One interactive console session: the editor, the engine connection and the render sink. *)
type t

(** A session over [client], rendering through [sink]. [prompt] defaults to ["fennec» "]. *)
val create : client:Console_client.t -> sink:sink -> ?prompt:string -> unit -> t

(** Redraw the prompt line. *)
val render_prompt : t -> unit

(** One turn of a session: wait up to [wait] seconds for an answer or a key ([keyboard], default true: stdin, in raw mode),
    take both in, and show what the app has printed meanwhile. Call it again and again until it is over: [`Quit] is Ctrl-D on
    an empty line (or the end of stdin), [`Closed] the end of the app. [`Interrupt] is a Ctrl-C with nothing running and
    nothing typed, which means whatever the program around it is. Any other Ctrl-C clears the line or ends the phrase that
    runs, and those typed ahead with it; they are evaluated one after the other. *)
val turn : ?keyboard:bool -> t -> wait:float -> [ `Ok | `Interrupt | `Quit | `Closed ]

(** Run a standalone console against the engine socket at [sock_path], and call it that of [app]: own the
    terminal in raw mode until Ctrl-D or the end of the app. Restores the terminal on exit. *)
val run : app:string -> sock_path:string -> unit

(** [eval_once ~sock_path phrase] — evaluate one toplevel phrase on the engine at [sock_path], with no
    terminal: what it prints, as it comes, and its result go to stdout, a type error or an exception to
    stderr. Whether it went well. What [fennec console --eval] runs. *)
val eval_once : sock_path:string -> string -> bool

(** [eval_script ~sock_path script] — evaluate the phrases of a script like {!eval_once}, one after the other as they come in, up
    to the first that fails. What [fennec console] runs when its input is no terminal. *)
val eval_script : sock_path:string -> in_channel -> bool
