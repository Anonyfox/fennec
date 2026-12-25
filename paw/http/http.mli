(* The portable HTTP vocabulary — request/response as pure data (Stdlib only, no Eio), shared by the
   native server and any client/tooling. Constructors + the URL-codec helpers; semantics (caching,
   negotiation) live in {!Http_semantics}, header lookup in {!Headers}. *)

(** What a client wants to do. *)
type meth = GET | POST | PUT | DELETE | PATCH | HEAD | OPTIONS | Other of string

val meth_of_string : string -> meth
(** Case-sensitive per RFC 9110 (["get"] is [Other "get"]). *)

val string_of_meth : meth -> string
(** As it is written in a request. *)

val reason_phrase : int -> string
(** The standard reason phrase; an unknown code yields [""] (a legal empty phrase), never a wrong one. *)

val has_body : int -> bool
(** Whether something follows the head of an answer with this status. Of a 204 and a 304 there is only the head, and a client takes
    whatever comes after it for the next answer. *)

type request = {
  meth : meth;
  path : string;
      (** the one form of its path, without the query: rules, routes, files and the log all go by this one. However a
          client writes it, [//admin/./users/%35/] is ["/admin/users/5"] here. See {!Paw_path.plain}. *)
  raw_path : string;  (** as the client wrote it, for whoever has to check a signature over it *)
  query_string : string;  (** the raw query, parsed lazily by the conn on demand *)
  headers : (string * string) list;
  body : string;
  host : string;  (** normalized Host without a port ([""] = absent) *)
  scheme : string;  (** "http" | "https" *)
  remote_ip : string option;  (** the peer's IP, when the transport knows it *)
  version : string;  (** "HTTP/1.1" etc. *)
}
(** What a client asks, whole. *)

val make_request :
  ?query_string:string ->
  ?headers:(string * string) list ->
  ?body:string ->
  ?host:string ->
  ?scheme:string ->
  ?remote_ip:string option ->
  ?version:string ->
  meth:meth ->
  path:string ->
  unit ->
  request
(** Build a request; the connection metadata defaults sensibly so tests (and a client) need only the
    essentials. [path] is as a client writes it. *)

type response = { status : int; headers : (string * string) list; body : string }
(** What it gets, whole. *)

val respond : ?status:int -> ?headers:(string * string) list -> ?content_type:string -> string -> response
(** A response from a body ([content-type] prepended; default 200, [text/plain]). *)

val text : ?status:int -> ?headers:(string * string) list -> string -> response
(** {!respond} with plain text in UTF-8. *)

val html : ?status:int -> ?headers:(string * string) list -> string -> response
(** {!respond} with a page in UTF-8. *)

val json : ?status:int -> ?headers:(string * string) list -> string -> response
(** {!respond} with what is JSON already. *)

val percent_decode : string -> string
(** Decode [%XX] escapes and ['+'] as space (the form-urlencoded convention). Allocation-free when
    there is nothing to decode; malformed escapes pass through literally. *)

val utf_8 : string -> string
(** The text itself if it is one, and U+FFFD in place of bytes that are no letter: what a browser makes of them. *)

val percent_encode : string -> string
(** Escape everything but the RFC 3986 unreserved set ([A-Za-z0-9-_.~]). *)

val parse_query : string -> (string * string) list
(** Parse ["a=1&b=two+words"] into percent-decoded pairs (a bare key yields [("k", "")]). *)

val split_target : string -> string option * string * string
(** What the line of a request asks for: ["/path?a=1"] is [(None, "/path", "a=1")]. A proxy is asked with a whole address,
    and a server has to understand that, too: ["http://example.com/path"] is [(Some "example.com", "/path", "")]. *)
