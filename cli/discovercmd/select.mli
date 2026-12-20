open Discover_model

(** Pick the APIs that should be shown in a discover card.

    Retrieval can return many correct-but-noisy candidates. Selection is the
    presentation stage: it prefers public facade APIs, avoids near-duplicate
    helpers, keeps distinct families visible, and lets strongly linked evidence
    pull exact action APIs such as [set_cookie] or [signal] into the card. [surface] is the surface
    channel's matches (commands and syntax that cover the task), best first — their rank there counts
    as a retrieval rank would. [redirects] is the advice that applies ({!Retrieve.redirects}): an item whose
    doc says to use another for this task yields to it. [verbatim] ({!Retrieve.verbatim}) are the items
    whose own doc says the task as one phrase: candidates whatever their retrieval rank. [rarest]
    ({!Retrieve.rarest_term}) is the task's most specific word: an item named by it leads. *)
val plan_uses :
  ?surface:public_item list ->
  ?redirects:(string * string) list ->
  ?verbatim:public_item list ->
  ?rarest:string ->
  terms:string list ->
  more:bool ->
  api_results:Retrieve.api_result list ->
  evidence_seed_items:public_item list ->
  public_items:public_item list ->
  unit ->
  public_item list

(** Pick the two representatives for an explicit comparison query. *)
val compare_pair :
  task:string ->
  terms:string list ->
  uses:public_item list ->
  public_items:public_item list ->
  (public_item * public_item) option

(** Does the task ask about TESTING ("write a browser test", "assert …")? The test library answers
    those; for anything else it proves a feature rather than builds it. *)
val test_intent : string list -> bool

(** Does the task ask to CHOOSE between options ("X vs Y", "choose …", "when to use …", "which …")?
    A plain "when" clause ("run code when a component mounts") does not. *)
val comparison_intent : string -> bool

(** A compound task's action and trigger: ["send a welcome email"], ["a user signs up"] for "send a
    welcome email when a user signs up". [None] for a simple task or a comparison. *)
val clauses : string -> (string * string) option
