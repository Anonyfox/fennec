(** Burrow's JSON, with what writes a frame straight into a buffer. UTF-8 passes through verbatim on output, and U+FFFD stands for
    bytes that are none; [\u] escapes (including surrogate pairs) decode on input.

    {[
      (* parse at the network boundary with the non-raising form, then read a field *)
      match Json.parse_opt body with
      | Some j -> Option.bind (Json.member "msg" j) Json.to_string_opt
      | None -> None
    ]} *)

(** A JSON value. *)
type t = Burrow_core.Json.t =
  | Null
  | Bool of bool
  | Number of float
  | String of string
  | List of t list
  | Obj of (string * t) list

(** Serialize a JSON value to a string. *)
val to_string : t -> string

(** {1 Straight into a buffer}

    For who has something else than a {!t} and needs none ({!Ejson} writes documents so):
    {[ Json.text (fun buf -> Buffer.add_char buf '['; Json.write_string buf "a"; Buffer.add_char buf ']') ]} *)

(** What the writer writes. *)
val text : (Buffer.t -> unit) -> string

(** A value. *)
val write : Buffer.t -> t -> unit

(** A string, with its quotes. *)
val write_string : Buffer.t -> string -> unit

(** A whole number. *)
val write_int : Buffer.t -> int -> unit

(** An object of these fields, each value written by the function. *)
val write_object : Buffer.t -> (Buffer.t -> 'a -> unit) -> (string * 'a) list -> unit

(** A list of these, each written by the function. *)
val write_list : Buffer.t -> (Buffer.t -> 'a -> unit) -> 'a list -> unit

(** Raised by {!parse} on malformed input. *)
exception Parse_error of string

(** Parse a JSON string. @raise Parse_error on malformed/trailing input, also on a text that is no UTF-8. Non-finite numbers
    serialize as [null] (JSON has no NaN/Infinity); nesting is bounded; malformed [\u] surrogates
    decode to U+FFFD. *)
val parse : string -> t

(** [parse_opt s] is [Some (parse s)], or [None] on malformed input — the non-raising form for the
    network boundary, where bad input is expected. *)
val parse_opt : string -> t option

(** The magnitude below which an integral number serializes as an integer (and {!Ejson} decodes to
    [Int]); at or above it, numbers stay floats. *)
val int_cutoff : float

(** What a number is as BSON: a whole one below that is an [Int], or an [Int64] where an [int] has no room for it, as in a browser. *)
val bson_of_number : float -> Bson.t

(** [member k j] is the value of object field [k] in [j], or [None] (also [None] for a non-object). *)
val member : string -> t -> t option

(** The string of a [String] value, else [None]. *)
val to_string_opt : t -> string option

(** The elements of a [List] value, else [None]. *)
val to_list_opt : t -> t list option
