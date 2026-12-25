open Discover_model

(** A ranked public API candidate. [coverage] is the fraction of normalized query
    terms matched by the API text or its linked evidence. *)
type api_result = {
  item : public_item;
  score : float;
  coverage : float;
}

(** A ranked source-backed proof item: example, test, doctest, or generated route
    fact. [coverage] is the fraction of normalized query terms matched by this
    evidence item. *)
type evidence_result = {
  ev : evidence;
  score : float;
  coverage : float;
  at : int;  (** its position in the snapshot's evidence *)
}

(** The words of one evidence item: all of them, those a card shows (label, text, file), the label's, the
    file's. *)
type window_words = { all : Normalize.Bag.t; shown : Normalize.Bag.t; headline : Normalize.Bag.t; file : Normalize.Bag.t }

(** The words of the evidence at a position ({!evidence_result.at}), worked out once per snapshot. *)
val window_words : snapshot -> int -> window_words

val apis : snapshot -> string list -> api_result list
(** Rank public APIs using fielded lexical search, character n-gram similarity,
    and source-evidence graph propagation. *)

(** [link_ranks snapshot ids] tells, for the evidence at a position, the first of [ids] whose API it uses,
    as its place in the list. *)
val link_ranks : snapshot -> string list -> int -> int option

val find_api : snapshot -> string -> public_item option
(** Resolve a discover API id or public path through the snapshot's runtime id table. *)

val evidence : snapshot -> string list -> api_result list -> evidence_result list
(** The places in the sources (tests, examples, routes, hazards) that fit the words of the task and the APIs found for it, the best first. *)

(** The advice that applies to a task: (item id, id of the item its own doc says to use instead), for
    each advisory sentence ("for X use Y instead") the task matches. *)
val redirects : snapshot -> string list -> (string * string) list

(** Every evidence window that uses the API with this id — its receipts, whatever the task's words. *)
(** An item's own doc: its doc without the sentences that redirect to another item ("use {!x}
    instead") — those words describe the other item, so they never make this one match a task. *)
val own_doc : public_item -> string

(** The items whose own doc says the task VERBATIM — its words (in order, normalized) as one phrase:
    "Server-Sent Events" for "server sent events". Fewer than two words is no phrase. *)
val verbatim : snapshot -> string list -> public_item list

(** The task's most specific word — the one clearly fewer public items mention than any other; [None] if there
    is none, or for a one-word task. *)
val rarest_term : snapshot -> string list -> string option

val linked_evidence : snapshot -> string -> evidence list
(** Rank examples, tests, doctests, and generated route facts for the current
    query and selected API candidates. *)

(** [test_intent terms] — is the task about testing ("write a browser test", "assert …")? Test windows
    seed only such a task. *)
val test_intent : string list -> bool

(** [proves_own ~testing ev item] — for a testing task ([~testing]), does [ev] sit in [item]'s own
    library, showing it as the SUBJECT under test rather than a tool for writing tests? Such a window
    earns [item] no rank there. *)
val proves_own : testing:bool -> Discover_model.evidence -> Discover_model.public_item -> bool

(** [ranked_kind ev] — the kind [ev] RANKS as: an inline test ranks as the example it also is; only a
    test file ranks as a test. *)
val ranked_kind : Discover_model.evidence -> Discover_model.evidence_kind
