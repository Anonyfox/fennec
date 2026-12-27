# How a page writes

A browser changes data by calling a method, and in no other way. There is no `allow` and no `deny`, the part of Meteor that its users regret most: whoever wants
to know what a browser may do reads the files of `web/methods/`.

```ocaml
(* web/methods/add_note.ml *)
let access = public
let call ~(text : string) () : Note.t = Note.create { Note.id = ""; text; at = now () }
let optimistic ~text = Note.create { Note.id = ""; text; at = now () }
```

A component says `Add_note.call ~text`. The signature is the contract for both sides: another name, one more argument or another type does not compile where the
method is called. What comes from outside of the app is read by the same signature first, and what does not fit is answered with 400 before `call` runs.

- **`access` runs first**, and what it returns goes to `call`. So `call` cannot be written without somebody having said who may.
- **`call` stays on the server** with all that only it uses. What it refuses comes back as `Error (code, reason)`, and the call is a signal that a component can show.
- **`optimistic` runs in the browser at once**, on the rows that the page has.

Below that is the method of Meteor's protocol, by name and with plain values: `Method.define` and `Reactive.handle`. Meteor's own client calls methods of Fennec by it. An app does
not need it.

## Shown before it is true

- What `optimistic` writes is a subscription of its own that comes before all others. Taking it back is ending that subscription, so nothing has to be undone by hand.
- It ends with the server's `updated`, which is sent only when the page has got all that the method has changed (`Reactive.fence`). If the method was refused, what was there before shows again.
- Both sides make the ids of new documents from one seed that goes with the call, for each collection by itself. The row that was shown and the one that comes are one row, as long
  as both create the documents of a collection in the same order.
- One that raises is logged and left out. The method runs all the same.

It predicts what `call` writes, cheaply, and has nothing in it that only the server can know. A collection with MongoDB's ObjectIds gets its real id with the answer, so such a row is replaced
once. On a mongod the changes come by a change stream, and `updated` can be ahead of them.

## In order, and at least once

The methods of a page run one after another, as in Meteor. One that has got no answer when the connection breaks is sent once more after the next one is there, with its old id and seed. So
a method may run twice. Where that matters `call` has to notice it, for example by an id that the page has made and sent along.

## Without a network

Nothing has to be written for it. While there is no connection the page shows what it has, `optimistic` goes on working, and the calls wait in their order. When there is one again the page
first says who it is, then asks again for what it has subscribed to, and then sends the calls, the oldest first. With `~pwa` they survive a reload as well ([PWA.md](PWA.md)).

A connection that is gone without a word is noticed within 25 seconds, by a ping. `Pulse.status` and `Pulse.pending_writes` are signals for whoever wants to show it.
