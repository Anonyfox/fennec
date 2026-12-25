(** A file of [web/handlers/] with a [load] is a page by itself, or any other answer: [load : Conn.t -> t outcome] runs on the
    server, and [view : t -> vnode] on both sides. This is what both sides need for that; the server's part is
    {!Fennec_web.Handler.serve}. Nobody calls it by name, since the ppx opens it in [load].

    Of all that [load] knows, only the payload goes to the browser, through its {!Sift} codec. A connection and a record of the
    database have none, nor has what is {!Server_only}, so a payload with one of them does not compile. *)

(** What [load] answers. The same payload can become a live page, a plain one or JSON. *)
type 'p outcome =
  | Render of 'p  (** the page, which its own bundle takes over in the browser *)
  | Html of 'p  (** the page without JavaScript *)
  | Json of string
  | Text of string
  | Redirect of string
  | Not_found
  | Error of int

(** Answer with the page, live in the browser: its first frame, the payload, and the bundle of this file. *)
val render : 'p -> 'p outcome

(** Answer with the same page as plain HTML, without a bundle. *)
val html : 'p -> 'p outcome

(** Answer with a value as JSON, through its codec. *)
val json : 'a Sift.t -> 'a -> 'p outcome

(** Answer with plain text. *)
val text : string -> 'p outcome

(** Answer with a redirect. *)
val redirect : string -> 'p outcome

(** Answer 404, with a page that says so in the chrome of the others. *)
val not_found : 'p outcome

(** Answer with an HTTP status that says no. *)
val error : int -> 'p outcome

(** [guard conn ~user ~login f] is [f id] for somebody who is signed in, and a redirect to [login] for anybody else:
    [guard conn ~user:Accounts.user_id ~login:"/login" (fun id -> render …)]. *)
val guard : 'conn -> user:('conn -> string option) -> login:string -> (string -> 'p outcome) -> 'p outcome

(** A value that [load] may use and that can not be in a payload, since it has no codec. *)
module Server_only : sig
  type 'a t

  val wrap : 'a -> 'a t
  val get : 'a t -> 'a
end

(** {2 Between the two sides} [name] is that of the file. *)

(** The id of the element with the [view] in it. It is around the [view] alone, so any document of an app fits. *)
val root : string

(** Where the bundle of a page is served. *)
val bundle : string -> string

(** Puts the payload into the page that is being rendered. *)
val send : 'a Sift.t -> name:string -> 'a -> unit

(** Reads it in the browser. A live page always has it: raises [Failure] otherwise. *)
val payload : 'a Sift.t -> name:string -> 'a
