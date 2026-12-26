# Yipchat — the realtime archetype

Den chat rooms: live messages, presence, "is typing…", unread badges and optimistic sends, on one DDP
socket. The spec is [CONCEPT.md](CONCEPT.md); this is the map of how it is built.

```sh
# from the repo root: the dev server on the embedded Burrow DB
fennec dev --port 9153 --target @examples/chat/dev _build/default/examples/chat/server.bc

# from this folder
fennec test http           # the SSR shell is the anonymous join form; unknown paths 404
fennec test browser        # THE proof: two isolated browsers, two foxes, one live pipeline
```

## Where each idea lives

| concern | file |
| --- | --- |
| the data — four collections, one record each | `collections/room.ml`, `message.ml`, `presence.ml` (ephemeral, `ttl`), `read.ml` (last-read per user × room) |
| publications, seed, the presence sweep | `server.ml` `setup` — `room.messages` is **windowed** and **typed**: `Message.in_room` (`collections/message.ml`) declares its params once, `Pulse.publish_with` takes `(room, n)` for `~where`/`~limit`, the feed subscribes with `Pulse.subscribe_with Message.in_room (room, n)` — "older messages" re-keys the feed with a bigger n |
| writes, each optimistic | `web/methods/` — `send_message` (length-checked, rate-limited per user), `create_room`, `heartbeat`, `mark_read` |
| who is calling (server-only) | `web/methods/who.ml` — the caller's handle from `Accounts.current ()` (the send throttle is `[@limit 10, 1.]` on `send_message`) |
| the one live SPA | `web/components/chat.mlx` (one socket; signed out → `join.mlx`, signed in → `room_list.mlx` + `room_view.mlx`) |
| the feed, pending state, "older messages" | `web/components/feed.mlx` |
| presence + typing | `web/components/room_view.mlx` — a heartbeat on mount and every 15 s (`Fur.every`), typing beats as keys go down, a 1 s clock so "is typing…" expires by itself, grey after a missed beat |

## Choices worth knowing

- **Presence is a collection anyway.** It is ephemeral, but it rides the same publish → merge box →
  client store → signal pipeline as the messages; a schedule removes rows nobody refreshed for
  `Presence.ttl` seconds.
- **Unread = a timestamp per user × room** (`reads`). The open room stamps itself whenever its
  `last_at` moves; a den with `last_at` past your stamp gets a badge. Your own sends stamp too.
- **Optimistic, honestly.** A send renders at once from the method's client simulation, marked pending
  (its author is unknown to the client), and the server's write replaces it on ack.
- **No handlers, no REST.** Methods and subscriptions only — the counterpoint to `../brochure/`.
- **Scrollback keeps its place.** Scrolled up past a little slack, new howls raise a "N new messages ↓"
  chip instead of moving you; the chip, or sending one yourself, takes you back down.
- **See the compensation:** open `/?slow=1` in a dev build and each send's server reply is held 1.5 s —
  the howl is on screen at once, dimmed, then settles (`Who.dev_delay`; release builds ignore it).
- **Installable, honestly offline.** `server.ml` declares the PWA once (`Fennec.Pwa.v`): the manifest, a
  service worker precaching the bundle and icons, and the head snippet are generated. Declaring it also
  makes the page's socket persist itself — subscriptions snapshot locally, so a reload (or an offline
  start) paints the dens, recent howls and you at once, buffered sends survive, and a built-in chip says
  "offline" when it is. Icons: `fennec image favicon public/favicon.svg -o public/` — one SVG in, the
  whole set out.

The browser suite proves the warm reload; the service worker's offline fallback itself is not driven
by these tests (hunt has no network-offline switch).
