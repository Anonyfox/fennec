(** The markup of a [.mlx] as the parser of OCaml's JSX wants it.

    That parser takes the children of an element to be expressions, so text is [<p>"Hello " (name)</p>] there. Here it is written
    as in JSX: [<p>Hello {name}</p>].

    - Text stands for itself, a [(] and an OCaml keyword too. Only [{] and [<] followed by a letter are not text; for these there is
      ["…"], and also where spaces count. Lines are joined as React does it: the space around a line break goes, and between two
      elements in one line it stays.
    - [{expr}] is a value, as a child and as an attribute, and may have elements in it.
    - [<>…</>] is several elements without one around them.
    - The attributes of HTML have their own names, [class], [for], [type], [data-room]. Those of a component are OCaml's.
    - [(* … *)] is a comment, also between elements.

    All other OCaml comes out byte by byte as it went in. *)

(** The text for the parser, and where everything is in the source. *)
val read : string -> string * Positions.t
