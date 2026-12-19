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
| publications, seed, the presence sweep | `server.ml` `setup` — `room.messages` is **windowed** (`~sort` + `~limit` from the subscription's params: "older messages" widens it) |
| writes, each optimistic | `web/methods/` — `send_message` (length-checked, rate-limited per user), `create_room`, `heartbeat`, `mark_read` |
| who is calling (server-only) | `web/methods/who.ml` — the caller's handle from `Accounts.current ()`, and the send throttle |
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

## Deferred from the concept

The PWA overlay (manifest, icons, offline shell), the "new messages ↓" chip and the dev-only `?slow=1`
latency demo are not built yet.
