(** What a Fennec app's own tests add to hunt: its dev server, its console, its hydrated pages. It is given the hunt of the app, so
    whoever only runs Fennec needs none.

    {[
      open Hunt.System
      module E2e = Fennec_e2e.Make (Hunt)

      let%system "the digest goes out on Monday" = fun sb ->
        let dev = E2e.dev sb in
        E2e.ready dev;
        ignore (E2e.console sb "Schedule.run_due ()");
        check "one mail" (contains (request 4001 "/_fennec/mailbox/messages.json").body "Your week")
    ]} *)

(** What these helpers use of [Hunt]. *)
module type HUNT = sig
  module Websocket : sig
    type t

    val send : ?binary:bool -> t -> string -> unit
    val receive : ?within:float -> t -> string
  end

  module Http : sig
    val websocket :
      ?headers:(string * string) list -> ?host:string -> ?endpoint:string -> ?protocols:string list -> string -> (Websocket.t -> 'a) -> 'a
  end

  module Browser : sig
    type page

    val wait_for : ?descr:string -> string -> page -> page
  end

  module System : sig
    type sandbox
    type proc
    type input

    val dir : sandbox -> string

    val spawn :
      sandbox -> ?at_time:string -> ?env:(string * string) list -> ?cwd:string -> ?input:input -> ?stderr:string -> string list -> proc

    val output : proc -> string
    val wait_output : proc -> ?timeout:float -> string -> unit

    val succeed :
      sandbox -> ?at_time:string -> ?env:(string * string) list -> ?cwd:string -> ?stdin:string -> ?stderr:string -> ?timeout:float -> string list -> string
  end
end

module Make (H : HUNT) : sig
  (** {1 Browser tests} *)

  (** Wait until the page is interactive: handlers attached, signals live, the socket open. The step after the first
      [goto] of a page that does more than show text:
      [page |> goto "/" |> E2e.hydrated |> click ".add"]. *)
  val hydrated : H.Browser.page -> H.Browser.page

  (** {1 The live connection}

      What the browser's side of the app does over its socket, without a browser, as whoever the HTTP test is signed in as. *)

  (** What a publication sends this person, until it says it is complete: each document with its collection. Authorization, from
      the outside:
      {[
        let%http "a rep sees their own dens" = fun () ->
          sign_in "rumi";
          let dens = E2e.published "book.dens" in
          assert (List.for_all (fun (_, den) -> Yojson.Safe.Util.(den |> member "owner" |> to_string) = "rumi") dens)
      ]}
      [params] are the publication's, as they go over the wire. Fails with the reason when the server refuses it. *)
  val published : ?params:Yojson.Safe.t list -> string -> (string * Yojson.Safe.t) list

  (** Call a method by name, as a hand-made client could: its result, or the reason it was refused with. What the app's own code
      may ask is better tested with [Fennec_testing.call]; this is for what it would never send. *)
  val called : ?params:Yojson.Safe.t list -> string -> (Yojson.Safe.t, string) result

  (** {1 System tests}

      [fennec test system] says which app and which [fennec] binary; run by hand, they are the current folder and
      the [fennec] on [PATH]. *)

  (** This app's [fennec dev], with a database and a temporary folder ([tmp]) of the scenario's own, unless [env] names others. It
      ends with the scenario. With [~input:Terminal] it speaks as it does to a person. *)
  val dev : ?args:string list -> ?env:(string * string) list -> ?input:H.System.input -> H.System.sandbox -> H.System.proc

  (** Until {!dev} has built the app and serves it. Its port answers earlier than that, while the first build runs.
      The limit (180 s) leaves room for a first build from nothing. *)
  val ready : ?timeout:float -> H.System.proc -> unit

  (** What {!dev} has told agents since it started, the oldest first: [kind], [summary], [trigger], [findings]. *)
  val told : unit -> Yojson.Safe.t list

  (** Evaluate one OCaml phrase in this app's [fennec console], on the database {!dev} serves, and return what it
      printed ([- : int = 3]). Fails with the output when the phrase does. The first one boots the console, the others of a
      scenario go to the same one: what a phrase defines or caches in memory, the next one sees. *)
  val console : H.System.sandbox -> string -> string

  (** {1 What is tested} *)

  (** The [fennec] binary under test. *)
  val fennec : unit -> string

  (** The app's folder. *)
  val app_dir : unit -> string

  (** The dune workspace the app is in. *)
  val root : unit -> string

  (** The app's built server, when the harness named it. *)
  val server_bc : unit -> string option
end
