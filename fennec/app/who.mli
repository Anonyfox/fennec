(** Who may open what. A layout, a page and an address for machines say it with [let access = …], where these words are at hand:

    {[ let access = public
       let access = signed_in
       let access = may Access.publish
       let access ~id = Access.own_order ~id     (* proves the very thing *)
       let access = opened public                (* below a layout that is closed *) ]}

    All are asked, from the layout inwards, before anything of the page runs. One that says no raises, as a workflow does: a guest is sent to the
    app's [login] page and comes back, somebody else gets a 403 with the reason, and [Fennec.not_found ()] is a 404, when even
    the existence is nobody's business. *)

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

(** The page, once its own question is answered. *)
val before : t -> Paw.t -> Paw.t

(** A page of an app: what its [layout] asks comes first, unless the page is {!opened}, and a guest who is refused is sent to [login]. *)
val inside : layout:t -> login:string option -> t -> Paw.t -> Paw.t

(** Whether anything is asked. *)
val is_closed : t -> bool
