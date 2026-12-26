(** What a file is, by the folder it is in. *)

type t =
  | Made  (** by [fennec], of the other files *)
  | Server  (** [server.ml] *)
  | On_the_server  (** the browser gets nothing of it: [workflows/], [services/] *)
  | Migration  (** [migrations/], on the server only *)
  | Seed  (** [seed/], on the server only, and nothing else can name it *)
  | Shared  (** [collections/], [lib/] *)
  | Component  (** [web/components/] *)
  | Method  (** [web/methods/] *)
  | Publication  (** [web/publications/] *)
  | Email  (** [web/emails/], on the server only *)
  | Page of { app : string; file : string }  (** [web/apps/shop/products/id_.mlx] is the file [products/id_.mlx] of the app [shop] *)

(** Of a path in the app. The error says where such a file belongs. *)
val of_path : string list -> (t, string) result

(** What is made at the top of an app, without its ending. *)
val made : string list

(** The folders with modules that every other one can name: all but [seed/] and the pages. *)
val shared : string list

(** All folders of an app. *)
val folders : string list

(** What of [known] is meant by a name with one letter wrong, missing, too many, or two in the other order. *)
val meant : string list -> string -> string option

(** The folders of an app by their names: the first that is nearly one of {!folders}, as a sentence. *)
val misspelt : string list -> string option
