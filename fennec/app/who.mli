(** Who may open what. A layout, a page and an address for machines say it with [let access = …], where these words are at hand:

    {[ let access = public
       let access = signed_in
       let access = may Access.publish
       let access ~id = Access.own_order ~id     (* proves the very thing *)
       let access = opened public                (* below a layout that is closed *) ]}

    All are asked, from the layout inwards, before anything of the page runs. One that says no raises, as a workflow does: a guest is sent to the
    app's [login] page and comes back, somebody else gets a 403 with the reason, and [Fennec.not_found ()] is a 404, when even
    the existence is nobody's business.

    What it returns is the proof, and goes to the functions of the page: the first plain argument of [load], of [submit], of each [let%action], of
    [get] and [post], and of the [view] of a page without a [load] or of a layout. So nobody looks up again who that is or which order it was. What is
    [public], or says nothing, has proved nothing: there it is [()].

    {[ let access ~id = Access.own_order ~id
       let view order (f : Form.ctx) = …
       let submit order (t : t) = … ]} *)

(** Anybody. *)
val public : unit -> unit

(** Who is signed in, and nobody else. *)
val signed_in : unit -> Fennec_accounts.Accounts.user_id

(** Whoever has this permission by the policy of the app. [why] is what the others are told. *)
val may : ?why:string -> Fennec_accounts.Accounts.Roles.Permission.t -> unit -> Fennec_accounts.Accounts.user_id

(** Whoever has this role in the whole app. *)
val in_role : ?why:string -> Fennec_accounts.Accounts.Roles.Role.t -> unit -> Fennec_accounts.Accounts.user_id

(** {1 What the ppx makes of it} *)

type t

(** What has no [access], or is [public]. It costs nothing. *)
val anybody : t

val asks : (Paw.Conn.t -> unit) -> t

(** The same without what the layout asks. *)
val opened : t -> t

(** A layout whose [view] shows what its [access] has proved. *)
val shows : t -> t

(** A page with the layouts that stand around it within that of the app, from the outside in. *)
val below : t list -> t -> t

(** Whether nobody is asked for a proof that one of its layouts shows: the page is {!opened}. *)
val lacks_a_proof : layout:t -> t -> bool

(** So large a body may come, of which the largest counts. What is larger is a 413, before it is sent or read. *)
val takes : int list -> t -> t

val body : t -> Paw.Body.policy option

type actions = Paw.Conn.t -> (string * (unit -> Fennec_web.Form.outcome)) list

(** What the [let%action]s of a component do, or of a page that its app draws, once it has said who may. *)
val does : actions -> t -> t

val actions : t -> actions option

(** The page, once its own question is answered. *)
val before : t -> Paw.t -> Paw.t

(** A page of an app: what its [layout] asks comes first, unless the page is {!opened}, and a guest who is refused is sent to [login]. *)
val inside : layout:t -> login:string option -> t -> Paw.t -> Paw.t

(** What stands behind the layout of the app: the page, once those further in are asked, unless it is {!opened}. *)
val further_in : t -> Paw.t -> Paw.t

(** The question of a page, asked once for a request however many want the proof. *)
val once : (Paw.Conn.t -> 'proof) -> Paw.Conn.t -> 'proof

(** [given proof f] is [f], which knows from [proof] what it is a function of. *)
val given : (Paw.Conn.t -> 'proof) -> ('proof -> 'a) -> 'proof -> 'a

(** Draws with the request that a page is drawn for. *)
val drawn : (Paw.Conn.t -> 'a) -> 'a

(** So many at once and then so many a second for each visitor: somebody who is signed in, or an address. It is counted once it is made. One more is a 429, which a form and an action say
    as any other refusal. *)
val limit : burst:int -> per_second:float -> Paw.Conn.t -> (unit -> 'a) -> 'a

(** {!limit} at an address for machines: where that asks who comes, each key in an [Authorization] header counts as one. *)
val limit_of : t -> burst:int -> per_second:float -> Paw.Conn.t -> (unit -> 'a) -> 'a

(** Whether anything is asked. *)
val is_closed : t -> bool
