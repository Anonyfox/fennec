(** What a Fennec app's own tests add to {!Hunt}: its dev server, its console, its hydrated pages.

    {[
      open Hunt.System

      let%system "the digest goes out on Monday" = fun sb ->
        let dev = Fennec_e2e.dev sb in
        Fennec_e2e.ready dev;
        ignore (Fennec_e2e.console sb "Schedule.run_due ()");
        check "one mail" (contains (request 4001 "/_fennec/mailbox/messages.json").body "Your week")
    ]} *)

(** {1 Browser tests} *)

(** Wait until the page is interactive: handlers attached, signals live, the socket open. The step after the first
    [goto] of a page that does more than show text:
    [page |> goto "/" |> Fennec_e2e.hydrated |> click ".add"]. *)
val hydrated : Hunt.Browser.page -> Hunt.Browser.page

(** {1 The live connection}

    What the browser's side of the app does over its socket, without a browser, as whoever the HTTP test is signed in as. *)

(** What a publication sends this person, until it says it is complete: each document with its collection. Authorization, from
    the outside:
    {[
      let%http "a rep sees their own dens" = fun () ->
        sign_in "rumi";
        let dens = Fennec_e2e.published "book.dens" in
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
val dev : ?args:string list -> ?env:(string * string) list -> ?input:Hunt.System.input -> Hunt.System.sandbox -> Hunt.System.proc

(** Until {!dev} has built the app and serves it. Its port answers earlier than that, while the first build runs.
    The limit (180 s) leaves room for a first build from nothing. *)
val ready : ?timeout:float -> Hunt.System.proc -> unit

(** Evaluate one OCaml phrase in this app's [fennec console], on the database {!dev} serves, and return what it
    printed ([- : int = 3]). Fails with the output when the phrase does. The first one boots the console, the others of a
    scenario go to the same one: what a phrase defines or caches in memory, the next one sees. *)
val console : Hunt.System.sandbox -> string -> string

(** The [fennec] binary under test. *)
val fennec : unit -> string

(** The app's folder. *)
val app_dir : unit -> string

(** The dune workspace the app is in. *)
val root : unit -> string

(** The app's built server, when the harness named it. *)
val server_bc : unit -> string option
