(** The languages of an app, and which one a visitor reads. The first of these that says one that there is:

    - the address, below a folder [lang_/]: [/de/about];
    - [let lang = "de"] in the layout of the app, or [let lang () = …] for what somebody has chosen in their account;
    - what a link to [?lang=de] has kept for this visitor, in a cookie;
    - what the browser asks for;
    - the language that the code is written in. *)

val embed : written_in:string -> (string * (int -> int) * string) list -> unit
(** The files of [texts/], as {!Fennec} puts them into the program: a language, the rule for its numbers, and all of its texts. *)

val has_texts : string -> bool
(** Whether there is a file of this language. The one of the code has none, or one with what Fennec says. *)

val lang : unit -> string
val all : unit -> string list

val during : string -> (unit -> 'a) -> 'a
(** In this language, whoever asks: a mail to somebody else, a test. *)

(** {1 Of a request} *)

val of_conn : Paw.Conn.t -> string

val of_app : Paw.Conn.t -> (unit -> string option) -> unit
(** What the layout of its app says. It is asked when the first text is wanted. *)

val is_there : Paw.Conn.t -> bool
(** Whether the language in its address is one: [/xx/about] is no page. *)

val keep : Paw.t
(** Answers [?lang=de] with the same page in that language, which the visitor gets from then on. *)

val have_a_language_below : string -> unit
(** There are pages whose language stands behind this in the address, as ["/shop"]. That it stands at the beginning is known already. *)

val read : string -> string
val written : string -> string
(** From the address of a page in a language, as [/de/sternzeichen/widder], to the path that its app knows, [/de/zodiac/aries], and back: {!Fennec_texts.Addresses}. *)

val as_written : string -> string list
(** A pattern in each of its languages, itself among them. *)

val one_address : moved:(string -> bool) -> Paw.t
(** Whoever asks for the path of the app is led to the address, so that a page has one. A pattern that is [moved] has none any more. *)

val one_form : Paw.t
(** {!Paw.Normalize_path}, which leads to the address at once. *)

val to_its_language : string -> Paw.t
(** From [/] to [/de], for an app whose pages are all below [lang_/]. Its pattern is given: ["/shop/:lang"]. *)

val alternates : ?origin:string -> Paw.Conn.t -> (string * string) list
(** The same page in each language with its whole address, where the address has one. *)
