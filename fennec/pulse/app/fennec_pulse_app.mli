(** The server data facade — the whole realtime data surface in ONE ambient module.

    It wraps the Reactive / server / Typed functors over the runtime-selectable {!Dynamic} backend
    (real MongoDB for a real global Mongo URL — [fennec dev] auto-starts one when mongod is
    available; [fennec test --mongo] supplies one per suite — or the in-memory engine for
    [MONGO_URL=:memory:]) so an app threads NO functors and NO backend instances. Declarations come
    from the [@@deriving collection] models; writes validate against them (an invalid value cannot
    reach the database); reads decode with the skip policy.

    What a browser watches and does stands in the files of [web/publications/] and [web/methods/], so a server only says what an empty database begins
    with:

    {[ let setup () = Fennec.Pulse.seed Task.collection [ { Task.id = ""; title = "Buy milk"; body = "" } ]
       let () = Fennec.serve ~on_start:setup [ Fennec.endpoint "web" [ Routes.main ] ] ]} *)

(** Conditions on what is stored, as [[%q …]] makes them. {!Filter.none} is met by nothing. *)
module Filter = Fennec_pulse_sift.Filter

(** The production backend (mem-or-mongo, chosen by the global Mongo env). *)
module D = Fennec_data

(** The reactive engine over {!D} — exposed so the publication/invocation/cursor types are nameable
    for advanced publications and method handlers. *)
module R : module type of Fennec_pulse.Reactive.Make (D)

(** The typed collection runtime over {!R} — exposed so [collection]'s [_ T.t] handle is nameable
    (the escape hatch for the full typed verb set: [find_one], [count], [distinct], [project], …). *)
module T : module type of Fennec_pulse.Typed.Make (R)

(** {1 Lifecycle} *)

(** The websocket of DDP, which [Fennec.endpoint] has by itself. This is for one of another kind: a widget on the pages of somebody else wants
    [~around:[ Pulse.serve_ddp ~origins:[ "blog.example.com" ] () ]] there. The data layer needs no app-level start: [Fennec.serve] installs the
    ambient Eio switch and (for a [burrow://] URL with an authority) opens the [mongosh] wire endpoint at boot, all decided by [MONGO_URL].
    @param path where the socket is, without a slash at the end (default: ["/websocket"], where the browser looks for it)
    @param origins the hosts whose pages may connect, instead of its own: ["app.example.com"], ["*.example.com"]. A browser sends the
    cookies along from any page, so without this it is only for pages of the same host (and for programs, which are no page). *)
val serve_ddp : ?path:string -> ?origins:string list -> unit -> Paw.t


(** {1 Collections} *)

(** The typed handle for a declaration — cached per name (one reactive collection, indexes reconciled
    once on first use), re-wrapped cheaply per call. The escape hatch when a verb below isn't enough. *)
val collection : 'a Def.t -> 'a T.t

(** {1 Server writes} — used inside method handlers (the one client write path). Each validates
    against the declaration and raises {!Sift.Invalid} on a bad value rather than writing it. *)

(** Insert a document, validated; returns the new [_id] (minted when the value's is empty). *)
val insert : 'a Def.t -> 'a -> string

(** Insert many in one write, which is much faster than one by one. If one of them is not valid, none is written. *)
val insert_many : 'a Def.t -> 'a list -> string list

(** Seed the database: insert the bootstrap documents, but ONLY when the collection is currently empty.
    Idempotent, so it is safe to call unconditionally from [on_start] on every boot. A durable dev DB
    (burrow) is seeded once and survives `fennec dev` restarts without accumulating duplicates; a fresh
    [:memory:] / temp e2e DB is always empty, so it re-seeds every run for a clean slate. To force a
    re-seed of a durable dev DB, reset it first with `fennec clean --db`. *)
val seed : 'a Def.t -> 'a list -> unit

(** [update def ~where m] — apply the modifier [m] (written with [[%set]], [[%inc]], …) to the matching
    documents and return how many changed. Updates MANY at once by default ([?multi] is [true]; pass
    [~multi:false] for the first match only). *)
val update : 'a Def.t -> ?multi:bool -> where:Filter.t list -> Update.t -> int

(** [upsert def ~where m] — update the match, or insert one when nothing matches ([Update.set_on_insert]
    covers insert-only fields). Returns (documents affected, the minted [_id] if it inserted). *)
val upsert : 'a Def.t -> ?multi:bool -> where:Filter.t list -> Update.t -> int * string option

(** [remove def ~where] — delete every matching document; returns how many were removed. To delete one
    document you hold, {!delete} it. *)
val remove : 'a Def.t -> where:Filter.t list -> int

(**/**)

(* what [Fennec.serve ~guard] says of each method and publication *)
val guard : (changes:bool -> string -> unit) ref


(** What the browser watches live, by its name and the types of its parameters. *)
module Publication = Fennec_pulse_method.Publication

(** What a method takes and gives, declared once for both sides. *)
module Method = Fennec_pulse_method.Method

(** {1 Publications and methods} *)

(** What a file of [web/publications/] becomes: whoever subscribes gets the rows that [query] names, for as long as they are there, and the page
    that asks for them has them in its first HTML. [access] says who may, and what it returns goes to the others: [visible] narrows the rows to
    those that this caller may see, and [show] is a row as they may see it. All of them know the caller, [Accounts.me ()].

    {[ let access = Fennec.Who.signed_in and query () = Note.query ()
       let visible me = Note.([%q author = me])                          (* in web/publications/my_notes.ml *)

       let () = Pulse.publish my_notes ~access ~visible:(fun () me -> visible me) query ]}

    An [access] that refuses, refuses the subscription: [Fennec.forbidden "Members only"] is a ["403"] with that reason, which [Pulse.refused] has in
    the browser, and any other exception a ["500"] and a line in the server's log. With [Fennec.not_found ()] nothing is sent, as if there were
    nothing, and the page is a 404. Parameters of another type, as an older page sends them, are a ["422"]. *)
val publish :
  'p Publication.t -> access:('p -> 'proved) -> ?visible:('p -> 'proved -> Filter.t list) -> ?show:('p -> 'proved -> 'doc -> 'doc) ->
  ('p -> ('doc, _) Rows.t) -> unit

(** Register a typed method handler — the single client write path. The handler shares the method's
    declarations with the client stub, so a renamed field/method is a compile error in every file. *)
val method_ : ('a, 'r) Method.t -> (R.invocation -> 'a -> 'r) -> unit

(* What [Fennec.serve] does not start with: a sentence for each name that two publications or two methods have. *)
val mistakes : unit -> string list

(* As this user, or as nobody, for what asks who the caller is. *)
val as_caller : string option -> (unit -> 'a) -> 'a

(**/**)

(** {1 The non-web core} — re-exported so a server / collections / workflows file opens ONE module. *)

(** Run a block in the transparent transaction: commit on return, roll back on raise, with
    read-your-writes throughout. Re-entrant — a nested call joins the enclosing transaction. *)
val transaction : (unit -> 'a) -> 'a

(** The workflow runtime behind the [@workflow] ppx (you rarely touch it directly). See
    {!Fennec_pulse_workflow.Workflow}. *)
module Workflow : module type of Fennec_pulse_workflow.Workflow

(** Recurring jobs that run at-most-once across replicas — the [@every] / [@cron] targets. Jobs do not wait for each other,
    and none runs beside itself: what comes due meanwhile is done once afterwards. A cron job may start up to half an hour
    late, when the server was busy with something else at its minute; what is due while no server runs is left out. *)
module Schedule : sig
  (** [every seconds ~name body] runs [body] every [seconds] (one slot per duration window). *)
  val every : float -> name:string -> (unit -> unit) -> unit

  (** [cron expr ~name body] runs [body] on a 5-field UTC crontab schedule. One that can never fire (hour 24, the 30th of
      February) keeps the server from starting, as one with a mistake does. *)
  val cron : string -> name:string -> (unit -> unit) -> unit

  (** The names of every registered job ([let[@cron …] digest () = …] registers ["digest"]) — to check
      in a test that a schedule is wired. *)
  val job_names : unit -> string list

  (** [cron_matches expr t] — does [expr] fire at unix time [t] (UTC)? (Exposed for tests.) *)
  val cron_matches : string -> float -> bool

  (** [now ()] — the time a job runs FOR: inside a job, its tick's time; elsewhere the wall clock.
      Compare against this in a [@cron] body (expire what's older than 30 days), never the wall clock,
      and a test that drives {!run_due} freezes time for the job too. *)
  val now : unit -> float

  (** [as_of t f] runs [f] as of the moment [t]: everything inside that asks {!now} — the workflows it
      calls, the reactions they trigger, the timestamps they write — sees [t]. A believable demo history
      (notes spread over the past weeks), a backfill, a test's scene set on a given day. Per fiber:
      nothing served meanwhile sees the pinned time. *)
  val as_of : float -> (unit -> 'a) -> 'a

  (** Test a cron job at a given time: [run_due ~now] runs every job due at [now] once, exactly as the
      server would at that instant (at-most-once claims included) — deterministic, time is an argument:
      {[ Pulse.Schedule.run_due ~now:(day 0 +. 7. *. 3600.)   (* the 07:00 digest fires *) ]} *)
  val run_due : now:float -> unit
end

(** {2 The data verbs} — ordinary functions you call inside a [@workflow]. They run in that workflow's
    transparent transaction (a raise anywhere rolls them all back), validate against the model, and need
    no [db] threaded. A "transition" is just a [@workflow] that reads, changes, and {!save}s. *)

(** [get def id] — find one document by its id: the aggregate with [_id = id], or [None] (a one-shot read). *)
val get : 'a Def.t -> string -> 'a option

(** [count def ?where ()] — count the documents in a collection (all, or those matching [where]),
    without decoding them. *)
val count : 'a Def.t -> ?where:Filter.t list -> unit -> int

(** All aggregates — a one-shot server read (what a browser sees reactively comes through a {!publish}ed publication). *)
val all : 'a Def.t -> 'a list

(** [find def ?where ?sort ?skip ?limit ()] — query a collection: the matching documents, sorted and
    windowed (skip, limit) in the engine, as a one-shot read — the same shape as a model's [where] /
    [all]. To paginate a list of documents, page [n] of size [k] is [~sort ~skip:(n * k) ~limit:k]; a
    live list pages with {!publish}'s [?limit]. *)
val find : 'a Def.t -> ?where:Filter.t list -> ?sort:Sort.t -> ?skip:int -> ?limit:int -> unit -> 'a list

(** [project def fields ?where ?sort ?skip ?limit ()] — {!find} for a part of each document: only the [fields] are read,
    as an object that has nothing else. For a list of large documents.

    {[ let best = Pulse.project Den.collection Den.([%fields name; score]) ~sort:Den.([%sort score desc]) ~limit:50 () in
       List.iter (fun d -> print_endline d#name) best ]} *)
val project :
  'a Def.t -> 'o Projection.t -> ?where:Filter.t list -> ?sort:Sort.t -> ?skip:int -> ?limit:int -> unit -> 'o list

(** [aggregate def row ?where stages] — sums, averages, visits a day: the database works the pipeline out over the
    documents that match, and gives back its rows, which are read by the codec [row] of a model of yours. The stages
    are MongoDB's. Raises [Failure] when a row is not as [row] says. Over many documents an index of columns with all the
    fields that it asks for, [let () = [%index columns (source, at)]] beside the model, makes that ten times less work.

    {[ module Source = struct type t = { name : string; [@key "_id"] visits : int } [@@deriving model] end

       let sources ~since =
         Pulse.aggregate Visit.collection Source.codec ~where:Visit.([%q at >= since])
           Bson.[ doc [ ("$group", doc [ ("_id", str "$source"); ("visits", doc [ ("$sum", int 1) ]) ]) ];
                  doc [ ("$sort", doc [ ("visits", int (-1)) ]) ] ] ]} *)
val aggregate : 'a Def.t -> 'row Sift.t -> ?where:Filter.t list -> Bson.t list -> 'row list

(** [create def v] — store a fresh aggregate (mints its [_id]) and return it. Validates; raises
    {!Sift.Invalid} on a bad value (rolling back the enclosing transaction). *)
val create : 'a Def.t -> 'a -> 'a

(** [save def v] — persist a full aggregate by its [_id] (the transition mechanism: read, change, save)
    and return it. What it has no more, a field gone to [None] or a list to [[]], the stored document loses; a
    field that the model does not have stays. A value whose id isn't stored yet is inserted under that id (an upsert — a per-user
    settings row keyed by the user's id is just [save]d), so a save is never silently dropped. Validates;
    raises {!Sift.Invalid} on a bad value (rolling back the transaction). *)
val save : 'a Def.t -> 'a -> 'a

(** [delete def v] — delete the document [v] by its [_id]; {!remove} deletes all that match a filter. *)
val delete : 'a Def.t -> 'a -> unit

(** Random ids and secrets — Meteor's [Random], server side: everything the isomorphic [Pulse.Random]
    has (generate an id with [Random.id ()]; [Stdlib.Random] included), plus [secret]. *)
module Random : sig
  include module type of Pulse.Random

  (** [secret ()] — an unguessable 43-character token (256 bits from the OS CSPRNG,
      URL-safe alphabet) for an API key, an invite link, a one-time code; [~n] sets the length. *)
  val secret : ?n:int -> unit -> string
end

(** File storage in the app's own database: store an uploaded file (a CV, an avatar, an attachment)
    and read it back, on every backend ([:memory:], burrow, mongod) and inside a workflow's transaction.
    Standard MongoDB GridFS underneath ([<bucket>.files] + [<bucket>.chunks], 255 KiB chunks — past the
    16 MB document limit, and visible to mongosh tools). Stored outside the webroot: the route that
    reads one back decides who may.

    {[
      let id = Pulse.Files.put ~filename:"cv.pdf" ~content_type:"application/pdf" bytes in
      …
      match Pulse.Files.get id with
      | Some (f, bytes) -> Paw.download ~content_type:f.content_type ~filename:f.filename bytes c
      | None -> Paw.not_found c
    ]} *)
module Files : sig
  (** A stored file's metadata. *)
  type file = {
    id : string;  (** the id {!put} returned *)
    filename : string;
    content_type : string;  (** as given to {!put}; ["application/octet-stream"] when not *)
    length : int;  (** bytes *)
    uploaded_at : float;  (** epoch seconds *)
  }

  (** [put ~filename bytes] stores a file and returns its id. [?bucket] (default ["fs"]) names the
      collection pair, to keep kinds of files apart. Chunks are written before the metadata, so a
      file is only visible once whole. *)
  val put : ?bucket:string -> ?content_type:string -> filename:string -> string -> string

  (** [get id] — the file's metadata and its bytes, or [None]. *)
  val get : ?bucket:string -> string -> (file * string) option

  (** [stat id] — the file's metadata alone, without reading its chunks. *)
  val stat : ?bucket:string -> string -> file option

  (** [delete id] removes a file and its chunks (a no-op for an unknown id). *)
  val delete : ?bucket:string -> string -> unit
end

(** Effects that ESCAPE the system — a webhook POST, a push, an analytics write you never want on the
    response path — owed through the transactional outbox, typed. Register one at module level with
    the payload's codec and its deliverer; [send] it from anywhere:

    {[
      type click = { slug : string; referrer : string; at : string } [@@deriving model]

      let click = Pulse.Outbox.define "click" codec (fun ~id c -> … record it, keyed by [id] …)
      …
      Pulse.Outbox.send click { slug; referrer; at }
    ]}

    [send] joins the enclosing workflow's transaction (a workflow that raises owes nothing) and is
    one local insert otherwise — never awaited. A resident worker delivers off every request path,
    at least once: [id] is the intent's stable id, the idempotency key that makes a redelivery
    harmless. When a deliverer raises, or has not come to an end after ten minutes, the log says so, and
    it is tried again after 1, 2, 4 … seconds and then every hour, for three days: a server that is away
    for a night gets what is owed to it. What could not be delivered by then is kept for thirty days in
    [_fennec_outbox], with the status ["failed"] and the reason. ({!Fennec.Mail.send} rides the same outbox.) *)
module Outbox : sig
  (** An effect carrying a ['a] payload. *)
  type 'a t

  (** [define kind codec deliver] — register the deliverer for effect [kind] (once, at module level;
      a second registration of the same kind is refused at boot). The effects of one kind are delivered
      one after the other. Where that waits for other servers, let some go beside each other with
      [at_once], so that a slow one does not hold up the rest; other kinds are not held up in any case. *)
  val define : ?at_once:int -> string -> 'a Sift.t -> (id:string -> 'a -> unit) -> 'a t

  (** [send effect v] — owe one delivery of [v]. *)
  val send : 'a t -> 'a -> unit
end
