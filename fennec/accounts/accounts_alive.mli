(** Which sessions the store has said to be alive, less than half a minute ago.

    A cookie is good for a day by itself. That its session was ended meanwhile, on another device or by another server, only the store
    knows, and to ask it for every request is too much. So a request asks once, and for the next ones that answer will do. What this
    server ends it forgets at once.

    {[
      let seen = Accounts_alive.make () in
      let is_alive session = Accounts_alive.is seen ~sid:session.sid ~since:session.iat ~uid:session.uid (fun () -> ask_the_store session) in
      Accounts_alive.forget seen (fun ~sid ~uid:_ -> sid = ended)
    ]} *)

(** What was heard lately, for one app. Any domain may ask it. *)
type t

(** Half a minute: a live connection asks as often. *)
val good_for : float

(** Nothing is known at first. [now] is the clock, in seconds. *)
val make : ?now:(unit -> float) -> unit -> t

(** Whether this session is alive, [since] telling its tokens apart. It asks if nobody has lately. A store that cannot say is no reason
    to sign everybody out. *)
val is : t -> sid:string -> since:float -> uid:string -> (unit -> (bool, 'error) result) -> bool

(** These have ended. An answer that is on its way just now is not kept either. *)
val forget : t -> (sid:string -> uid:string -> bool) -> unit
