(** What a browser may have in a smaller form has that beside it, ["app.js.br"] of ["app.js"], and Paw sends it to whoever reads brotli. It is made once, with a
    release, and on all cores: it takes too long to be made for a visitor. *)

(** The smaller forms of these files, given by name and bytes. A picture has none, nor has what is a few words long. *)
val forms : (string * string) list -> (string * string) list
