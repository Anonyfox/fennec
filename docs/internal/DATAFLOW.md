# From the database to the page, and back

What Meteor is loved for: the server publishes a query, a page subscribes to it, and shows what is there now for as long as it is open. In Fennec this
layer is Pulse. This page says how a change gets from one end to the other. How it is used is in [`fennec/pulse/`](../../fennec/pulse/README.md).

```
 burrow          in memory · on disk · a mongod        one engine or one driver, by MONGO_URL
   │ observe_changes: added, changed, removed
 Reactive        collections, publications, methods    fennec/pulse/reactive.ml
   │ a delta, with the subscription that it is for
 DDP             the session of one page, a websocket  fennec/ddp, fennec/pulse/server
 ──┼──────────────────────────────────────────────── the network
 Merge_store     what this page may see now            fennec/pulse/live
   │ a signal for each collection
 Fur             draws what has read the signal
```

## The way of a change

1. A workflow or a method writes.
2. The database tells everybody who observes a query that the document belongs to: which fields have changed, and which are gone. In memory and on disk that
   happens with the commit; a real MongoDB tells it by a change stream, one for each collection.
3. The session sends it to the page with the name of the subscription.
4. The page merges it into what it has, and the signal of that collection changes.
5. Whatever has read the signal is drawn again.

**The first time** a subscription gets all documents of its query and then `ready`. When the server draws a page it asks the same publication, as the person
that the page is for, and the documents come along in the page. So the browser shows them before it has a socket.

## Why it is cut there

- **The server keeps no copy of what a page has.** Several subscriptions of a page can show the same document with different fields. Meteor merges them on the
  server, for each page. Here the page does: it knows which subscription gave which field, and a document goes when the last one that showed it ends.
- **Who asks the same gets the same query.** A change is compared with a query once, however many pages have subscribed to it.
- **The database is one module type**, `Backend.S`, so what an app does with `:memory:` in a test it does with a MongoDB in production.
- **It is Meteor's DDP.** Meteor's own client can talk to this server, by `/websocket` and by `/sockjs`.

## Writing from a page

A method is the only way: there is no `allow` or `deny`. With a stub the page shows the result at once ([METHODS.md](METHODS.md)).

- What the stub writes is a subscription that comes before all others, so taking it back is ending that subscription.
- It ends when the server says `updated`, and the server says so only after it has sent what the method has changed. Therefore nothing flickers in between.
- Both sides make the ids of new documents from the same seed. The row that the page has shown and the one that comes are one.
- After a lost connection a method without an answer is sent once more.

## On several cores

The server runs on all cores, and a change may come from any of them.

> A lock guards a snapshot or a commit. Nothing is called and nothing is sent while one is held, and never is a second one taken.

So there is no order of locks that somebody could get wrong. A change is put into a queue together with its commit, and one core at a time empties the queue,
in the order of the commits (`Fanout`). Whoever begins to observe gets the snapshot and all that has happened since, each once.

A page that reads slowly holds up nobody: a message goes into the queue of its connection, and one fiber writes them. At 16 MB the connection is ended, and the
page comes back and asks for what it lacks. One that is gone without a word is noticed after two minutes.

Between several servers it is MongoDB that tells the changes. With Burrow on disk there is one server, as its files belong to one process.
