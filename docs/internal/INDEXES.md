# INDEXES — declarative, reconciled, full-stack (design → as-built)

Indexes are the next data-story milestone. The bar: Meteor works (a decade of `createIndex` at
startup), but has three real gaps we close.

## Meteor's gaps, and our answers

1. **Imperative, scattered.** Meteor calls `Tasks.createIndex(...)` in startup code, away from the
   model. → **Declarative, co-located, typed:** `Index.declare collection Index.[ asc Fields.done_;
   unique (asc Fields.email) ]` right under the model. Field handles ⇒ a renamed field is a
   compile error in the index too.
2. **No drift management.** Remove a `createIndex` call and the index lingers in mongod forever
   (orphan); you must remember to `dropIndex`. → **Boot reconciliation:** at startup we diff the
   DECLARED set against what mongod actually has, create the missing, and DROP the orphans we
   created — tracked by a deterministic fennec name prefix (`fx_…`) so we never touch `_id_` or a
   hand-made index. Idempotent; re-running is a no-op; identical declared sets across instances
   converge (multi-instance safe — create/drop are idempotent server-side).
3. **No dev/test parity.** Meteor's minimongo ignores `unique`, so a uniqueness bug only appears in
   production. → **Minimongo enforces unique** in-engine: an insert/update violating a declared
   unique index fails the same way prod does, so tests and the in-memory backend catch it.

## Lifecycle (graceful, full-stack)

- **Where:** `Index.declare` registers (global, like the publication/method registries); reconcile
  runs inside `T.attach` (boot, Eio context) — declaring + attaching = indexes ensured.
- **Graceful:** a failed build (e.g. a unique index over already-duplicate data) is caught, logged
  loudly with the index name + reason, and the server continues (a missing index degrades perf, not
  correctness — crashing is worse). Underneath, `T.prepare` raises unless it is given `~failed`.
- **Backend-virtual:** `Backend.S` gains `ensure_index`/`drop_index`/`index_names`. Native →
  mongod create/drop/list. Mini → unique-constraint enforcement (parity) + name tracking; non-unique
  in-memory indexes are declared-but-no-op (the in-memory scan doesn't need them — actual in-memory
  index acceleration is a noted perf seam).
- **Names encode the spec** (fields + directions + unique), so a changed declaration yields a new
  name → the old is dropped and the new created automatically (a "migration" with no migration file).

## Surface

```ocaml
type t = { id : string; email : string; team : string } [@@deriving collection ~name:"users"]
let () = [%index unique email; team]
```
The `[%index …]` DSL (sibling of `[%q]`/`[%sort]`) reads bare field names: a field alone is an
ascending single-key index, `unique x` marks it unique, `desc x` descends, `author.email` is a field
of an embedded record or of those in a list, a tuple `(a, b)` is a compound key — no `Def`/`Index`/`asc`/`Fields` tokens. It expands to the typed `Def.index collection
[ … ]` (the hand-written escape, still available). That's the whole story — declared once,
reconciled at boot, enforced in-memory and in mongod.

`unique` on an option or a list speaks of the documents that have a value there: a user without a
nickname is no double of another one without. To a database both have the value null, so such an index
is a partial one (`{nickname: {$gte: ""}}`), and its name begins with `fx_up_`.

`columns (source, at, ms)` is Burrow's index of columns (`{"$**": "columnstore"}` with a
`wildcardProjection`, named `fx_c_…`): it finds no document, but `Pulse.aggregate` and a count that ask
for nothing else are answered out of it. In memory and on a MongoDB there is none, and nothing is said.
