(** What an app says, in the language of whoever reads it. In the code it stands in the language that it is written in, and [texts/de.po] has the others:

    {[
      <h1>{t "Your cart"}</h1>
      <p>{t "Hello {name}" ~name:user.name}</p>
      <p>{t "{n} item" ~many:"{n} items" ~n:(List.length items)}</p>
      <p>{t "I accept the <a>terms</a>" ~a:(fun words -> <a href="/terms">{words}</a>)}</p>
      <th>{t "Open" ~context:"state of an order"}</th>
    ]}

    [t] with a text in quotes is read when the file is compiled, so that every text is known, and a value that is missing is no program. [fennec texts]
    writes what is new into the files of [texts/]. *)

val lang : unit -> string
(** The language of this page, of this mail: ["de"]. *)

val all : unit -> string list
(** Those that there are, the one of the code first. A page has it in its address below a folder [lang_/], and a link to [?lang=de] keeps it for a visitor. *)

val here : string -> string
(** This page in another language, for the menu of them: [each (all ()) (fun l -> <a href=(here l)>{l}</a>)]. It is the address of that page where the language stands in it,
    and [?lang=de] elsewhere. *)

val number : ?decimals:int -> float -> string
(** As this language writes it: [number ~decimals:2 1234.5] is ["1,234.50"], and ["1.234,50"] in German. A day is said in it by [Fur.Time.long] and [short]. *)

(** {1 What [t] becomes} *)

val say : string -> string
val say_in : string -> string -> string
(** In a context. *)

val count : ?context:string -> string -> string -> int -> string
(** [count "{n} item" "{n} items" 3] *)

val fill : string -> (string * string) list -> string
val pieces : text:(string -> 'a) -> string -> (string * string) list -> (string * ('a list -> 'a)) list -> 'a list
(** With what stands between [<a>] and [</a>] given to the function of this name. *)

val key : ?context:string -> string -> string

(** What a text wants to be given, each name once and in order. *)

val holes : string -> string list
val marks : string -> string list

val words : string -> string list
(** What stands between them. *)

(** {1 What is said already} *)

val known : string -> string
(** A sentence that was made without knowing who reads it, like ["must be at most 90 characters"] of a type or ["Email already exists: a@b.org"] of a
    login: in the language of this visitor, if [texts/] has it, with [{n}] for its number or [{it}] for what stands behind the colon. *)

(** {1 Where they come from} *)

type source = {
  lang : unit -> string;
  all : string list;
  find : string -> string array option;  (** by {!key}: one, or a form each *)
  form : int -> int;
  here : string -> string option;  (** the address of this page in a language, if that stands in it *)
}

val source : source ref

module Addresses = Addresses
