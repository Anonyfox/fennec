(** A form that the server draws: what each of its fields shows, and what is wrong with it. *)

(** What a form handler's [view] gets: what was sent, the message of a redirect, and what is wrong. It is made for you; [view] and its
    components read it. *)
type ctx

(** [sent] is what somebody has submitted, if this is the answer to it. *)
val told : Sift.error list -> Sift.error list
(** In the language of whoever fills in the form. *)

val ctx : ?sent:(string * string) list -> ?flash:string -> ?alert:string -> ?errors:Sift.error list -> unit -> ctx

(** The flash banner: the notice ([p.flash]) and the alert ([p.flash.alert], [role="alert"]); empty
    without a message. *)
val flash : ctx -> Fur.vnode

(** An edit form's stored record, typed: [let f = Form.prefill f codec { title = l.title; region = l.region; … }]
    — the record literal is the form's own type (the compiler checks every field is given), and the
    codec writes each one as its input would submit it (an enum as its slug, a number as digits, a
    ticked box, a list as repeated values). {!value}/{!checked}/{!values} then start from it before
    the first POST — no per-field [~initial], no [string_of_int]. *)
val prefill : ctx -> 'a Sift.t -> 'a -> ctx

(** A typed value as the [(name, value)] pairs a form would submit for it (what the server's [Form.read] reads back;
    {!prefill} is built on it). *)
val wire_pairs : 'a Sift.t -> 'a -> (string * string) list

(** What an input shows: on the re-render after a POST, exactly what was submitted for [name] (a field
    the user cleared stays cleared); before any POST, [initial] if given, else the {!prefill}ed value,
    else [""]. *)
val value : ?initial:string -> ctx -> string -> string

(** A checkbox's state, the same way: after a POST whether it was ticked (an unticked box sends
    nothing), before it [initial] if given, else whether the {!prefill}ed record has it ticked. *)
val checked : ?initial:bool -> ctx -> string -> bool

(** Every value of a multi-valued field (a checkbox group, a multi-select), the same way: after a POST
    the submitted ones, before it the {!prefill}ed list. *)
val values : ctx -> string -> string list

(** Whether this render answers the form's own POST — a re-render after a refused submit. *)
val posted : ctx -> bool

(** What is wrong with one field, by its name, and with [""] what is wrong with the form as a whole. Nothing if all is well. *)
val error : ctx -> string -> Fur.vnode

(** What is wrong and has no {!error} on the page, which the server then shows above it. Meaningful once the view is drawn. *)
val unshown : ctx -> Sift.error list
