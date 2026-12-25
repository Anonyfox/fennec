(** A path with holes, as a route declares it, the same for the routes of a server and for the pages in a browser.

    [:tag] stands for one name, and [*rest] at the end for all that follow, also for none; [*] alone is called ["*"]. A colon
    or a star that only stands there is written [%3A] or [%2A].

    {[
      let tag = Paw_pattern.of_string "/tags/:tag"
      let () = assert (Paw_pattern.read tag (Paw_path.split "/tags/AC%2FDC") = Some [ ("tag", "AC/DC") ])
      let () = assert (Paw_pattern.fill tag [ ("tag", "AC/DC") ] = "/tags/AC%2FDC")
    ]} *)

(** A path that was read once, for many to be compared with it. *)
type t

(** Reads it as a route has it. Nothing is wrong: what is no hole stands for itself. *)
val of_string : string -> t

(** The one path that it stands for, plain, if it has no hole. *)
val path : t -> string option

(** What stands in the holes, by their names and as it is meant, if the pattern takes a path; the path is given as the names
    of a plain one ({!Paw_path.split}). In a rest a slash that belongs to a name stays [%2F], and only that: so each slash in
    it parts two names, and nobody gets below a guarded path by escaping the slash after it. *)
val read : t -> string list -> (string * string) list option

(** The plain path with these in its holes, each written as a name, and of a rest each part between two slashes.
    @raise Invalid_argument for a hole without a value *)
val fill : t -> (string * string) list -> string

(** A plain path that this pattern takes, with each slash in its rest as one between two names, also an escaped one: a link
    in which the rest was written as one name. *)
val spread : t -> string -> string option
