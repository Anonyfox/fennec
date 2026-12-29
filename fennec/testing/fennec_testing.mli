(** An app's data layer under test — a plain executable in [test/core/], no server, no socket:

    {[
      let () =
        Fennec_testing.run @@ fun () ->
        Accounts.start (); Accounts.boot ();
        let den = Book.add_den (mara, "Den of Thorns", …) in
        Fennec_testing.check "a rep's new den is their own" (den.owner = rumi);
        Fennec_testing.check "a viewer adds nothing" (Fennec_testing.forbidden (fun () -> Book.add_den (ash, …)));
        Fennec_testing.check "the welcome went out" (List.length (Fennec_testing.mails_to "rumi@den.example") = 1)
    ]}

    Workflows, collections, reactions and the scheduler are called like ordinary functions; a method is
    called as a user with {!call}. *)

(** {2 The names of an app}

    As in its own files, for a test that looks at what is stored. *)

module Sift = Fennec_pulse_sift.Sift
module Bson = Fennec_bson.Bson

(** [run f] boots the data layer the way [Fennec.serve] does and runs [f] inside it:
    - the store is a fresh embedded engine in a temp dir ([burrow://…], what [fennec dev] and a
      single-box deploy run) — removed when the program exits, pass or fail. [?db], else
      [FENNEC_TEST_DB] (e.g. [FENNEC_TEST_DB=:memory:]), picks another;
    - a test secret stands in for [FENNEC_SECRET] unless one is set;
    - passwords are hashed quickly instead of slowly, so accounts cost a test nothing;
    - [Fennec.net], [Fennec.clock] and [Fennec.sleep] are there, for a stand-in of a service that the test runs itself;
    - outgoing mail is captured, never sent: read it with {!mails} / {!mails_to};
    - the migrations have run, and what [let%ensure] says is there. What is in [seed/] is not. *)
val run : ?db:string -> (unit -> unit) -> unit

(** [run_env f] is {!run} handing [f] the Eio environment — for a test that needs the clock, domains
    ([Eio.Stdenv.domain_mgr]) or the network itself. *)
val run_env : ?db:string -> (Eio_unix.Stdenv.base -> unit) -> unit

(** {2 Checks} *)

(** [check what cond] prints [ok: what], or [FAIL: what] and exits 1. *)
val check : string -> bool -> unit

(** [raises f] — the exception [f ()] raised, if any. *)
val raises : (unit -> 'a) -> exn option

(** [missing f] — [f ()] refused with [Fur.Missing] (a thing that doesn't exist {e for this caller}). *)
val missing : (unit -> 'a) -> bool

(** [forbidden f] — [f ()] refused with [Fur.Forbidden]. *)
val forbidden : (unit -> 'a) -> bool

(** [invalid f] — [f ()] refused its input: [Fur.Invalid] ([Fennec.invalid]), or a collection write
    the model refused ([Sift.Invalid]). *)
val invalid : (unit -> 'a) -> bool

(** [refusal f] — the reason [f ()] was refused with, [Fur.Forbidden], [Fur.Invalid] or [Sift.Invalid]
    (its violations joined):
    [refusal (fun () -> Packs.found sable "  ") = Some "Give the pack a name"]. *)
val refusal : (unit -> 'a) -> string option

(** [contains text part] — whether [part] occurs in [text]: in a mail's body, a rendered page, a document as JSON. *)
val contains : string -> string -> bool

(** {2 Methods and mail} *)

(** [call ~user (fun () -> Move_card.call ~card ~before:"")] is what the method returns to this user, or to nobody in particular without
    [user]. All is as when a browser calls it: its [access] is asked, and what goes over the wire is written and read. What it
    refuses is raised, see {!forbidden}. *)
val call : ?user:string -> (unit -> ('r, string * string) result option Fur.signal) -> 'r

(** [sees ~user (fun () -> Cards_of_board.live ~board)] are the rows that a publication has for this user, as they are now. *)
val sees : ?user:string -> (unit -> 'row Fur.signal) -> 'row

(** [scans f] — the queries [f] made that read a whole collection to find some of it, for want of an index, each once:
    [scans (fun () -> Book.agenda rumi) = []]. In a test's little database they are quick; on the day the collection has a
    million documents they are not. *)
val scans : (unit -> 'a) -> string list

(** {2 Migrations} *)

(** [migrate "prices_in_cents"] runs that migration, once more, over what the test has stored in the old shape:
    {[
      Fennec_testing.store "products" [ Bson.(doc [ ("_id", str "stove"); ("euros", int 129) ]) ];
      Fennec_testing.migrate "prices_in_cents";
      Fennec_testing.check "in cents" (List.map (fun p -> p.Product.price) (Pulse.all Product.collection) = [ 12_900 ])
    ]} *)
val migrate : string -> unit

(** Documents as they are, without a look at the type. *)
val store : string -> Bson.t list -> unit

(** All of a collection, in the order of the [_id]s. *)
val stored : string -> Bson.t list

(** {2 Mails} *)

(** Every mail sent since {!run} began, oldest first. *)
val mails : unit -> Fennec_mail.t list

(** The mails sent to one address. *)
val mails_to : string -> Fennec_mail.t list
