(* The starter magazine. A dozen dispatches from the fennec desert world — dune life, burrow engineering,
   and interviews with the local foxes — so pagination (page size 5 → 3 pages), tag pages, and author
   pages are all real the moment `fennec dev` boots. Two are left as drafts (published_at = "") to exercise
   the drafts-never-leak guarantee. The slugs are the permanent keys. *)

let article ~slug ~title ~author ~tags ~date ?(draft = false) ?(hero = "") body : Article.t =
  { Article.id = "";
    slug;
    title;
    body;
    tags;
    author;
    hero;
    published_at = (if draft then "" else date);
    draft }

let articles : Article.t list =
  [ article ~slug:"the-morning-the-dunes-moved" ~title:"The morning the dunes moved" ~author:"vera"
      ~tags:[ "dispatches"; "field" ] ~date:"2026-03-14 07:20:00"
      {md|The wind came up before dawn and by the time the sun cleared the ridge the whole eastern field
had **walked half a length north**. This is not unusual in the shifting season, but it is always a
surprise to wake up with your front door facing a new direction.

We spoke to three burrows along the drift line. All reported the same thing: a low hum through the sand
around four in the morning, then stillness.

> "You learn to sleep with one ear to the floor," said one resident, who asked not to be named on
> account of still being asleep.

Keep your markers deep and your maps loose.|md};

    article ~slug:"shoring-a-tunnel-that-wants-to-close" ~title:"Shoring a tunnel that wants to close"
      ~author:"dig" ~tags:[ "engineering" ] ~date:"2026-03-11 09:00:00"
      {md|Every young digger learns the hard way that a tunnel is not a hole — it is a *disagreement with
gravity that you are, temporarily, winning*.

Here is the order of operations we teach at the desk:

1. Read the grain before you dig. Sand has a mood.
2. Never open a span longer than a body-length without a rib.
3. Pack the crown, not the floor.

A good rib is dry grass twisted against the roll of the wall. If it creaks when you set it, it is doing
its job. If it is silent, it is lying to you.|md};

    article ~slug:"tea-with-the-cartographer" ~title:"Tea with the cartographer" ~author:"sable"
      ~tags:[ "interviews" ] ~date:"2026-03-07 16:30:00"
      {md|Old Fennlow has mapped these dunes for forty years, which is a strange thing to do given that
they move. I asked her how you map something that refuses to hold still.

"You don't map the sand," she said, pouring. "You map the **wind**. The sand is just the wind's
handwriting."

We talked for three hours. I have transcribed the parts that will fit.|md};

    article ~slug:"a-field-guide-to-desert-quiet" ~title:"A field guide to desert quiet" ~author:"vera"
      ~tags:[ "field"; "life" ] ~date:"2026-03-02 06:10:00"
      {md|There are at least four kinds of quiet out here and it pays to know them apart.

- The **empty** quiet, before anything is awake.
- The **holding** quiet, when something is deciding whether you are a threat.
- The **after** quiet, once the hawk has passed.
- The quiet you make yourself, which is the only one you can trust.

Learn to name them and the desert stops being lonely and starts being a conversation.|md};

    article ~slug:"why-your-cache-collapsed" ~title:"Why your cache collapsed (and how to dig it back out)"
      ~author:"dig" ~tags:[ "engineering" ] ~date:"2026-02-24 11:45:00"
      {md|A store chamber is a burrow like any other, and it fails the same way: slowly, then all at once.

The usual culprit is **moisture from below** — you dug too close to the damp line to keep the walk short.
Convenient in spring, catastrophic by summer when the wall lets go.

Dig the store *up-slope* of the sleeping chamber, even if it costs you a few extra lengths of tunnel.
Future-you, standing in a pile of last season's seeds, will thank present-you.|md};

    article ~slug:"the-hawk-schedule" ~title:"The hawk schedule" ~author:"vera" ~tags:[ "field"; "sky & sand" ]
      ~date:"2026-02-18 08:00:00"
      {md|The hawks keep better time than we do. Here is roughly when they work, based on a season of
nervous observation from a very small hole.

They favour the hours after the sand warms and before it bakes. Midday they rest; so should you, but not
in the open. Dusk they hunt again, hungrier.

None of this is a guarantee. It is a *forecast*, and the desert does not sign contracts.|md};

    article ~slug:"interview-the-night-digger" ~title:"Interview: the night digger" ~author:"sable"
      ~tags:[ "interviews"; "engineering" ] ~date:"2026-02-10 20:15:00"
      {md|Most burrows are dug by day. Bristle digs by night, and has done for years, which makes him
either a genius or a contrarian. Possibly both.

"Sand's cooler," he shrugged. "Cuts cleaner. And nobody watches over your shoulder telling you the crown's
too thin."

We went out with him for one shift. It was very dark and we were largely useless. Read on for what we
learned, mostly about ourselves.|md};

    article ~slug:"reading-the-ripple-lines" ~title:"Reading the ripple lines" ~author:"dig"
      ~tags:[ "engineering"; "field" ] ~date:"2026-02-03 10:30:00"
      {md|The little ridges the wind leaves in the sand — ripple lines — are a **free soil report** if you
know how to read them.

Tight, sharp ripples mean fine, packable grain: good digging, poor drainage. Broad, lazy ripples mean
coarse sand: fast to move, quick to collapse. Cross-hatched ripples mean the wind can't make up its mind,
and neither should you.

Walk the site before you commit. The ground is telling you where to put your door.|md};

    article ~slug:"the-great-seed-market" ~title:"The great seed market returns" ~author:"vera"
      ~tags:[ "dispatches"; "life" ] ~date:"2026-01-27 12:00:00"
      {md|Once a season the drift-line clans gather to trade, argue, and pretend they are not counting each
other's stores. This year's market was the largest in memory.

Rates were strong for dry grass and weak for anything that had been *near* water. One trader tried to pass
off damp seed as "morning-fresh" and was politely buried up to the ears.

A good time was had. A better time was had by the seed.|md};

    article ~slug:"draft-notes-on-the-flood-chamber" ~title:"Notes on the flood chamber (unfinished)"
      ~author:"dig" ~tags:[ "engineering" ] ~date:"" ~draft:true
      {md|Rough notes, do not publish yet — need to verify the drainage angle with Bristle before this goes
out. The idea: a **sacrificial lower chamber** that floods first and on purpose, sparing the stores above.

Open questions:

- How steep before the water outruns the sand?
- Does the smell drive everyone out anyway?

TODO: numbers.|md};

    article ~slug:"an-oral-history-of-the-old-well" ~title:"An oral history of the old well" ~author:"sable"
      ~tags:[ "interviews"; "life" ] ~date:"2026-01-19 15:40:00"
      {md|Nobody dug the old well. It was simply *there*, the elders say, when the first burrows went in.

We collected the stories before they drift away like everything else out here. Some contradict each other.
All of them are true in the way desert stories are true — which is to say, usefully.|md};

    article ~slug:"draft-the-spring-forecast" ~title:"The spring forecast (embargoed)" ~author:"vera"
      ~tags:[ "field"; "dispatches" ] ~date:"" ~draft:true
      {md|Holding this until the almanac fox confirms. Early signs point to an **early thaw** and a short,
violent wind season. If that holds, shore your east walls now and do not, under any circumstances, dig a
new store before the first calm.

Do not publish until confirmed.|md} ]

let seed () =
  List.iter (fun article -> ignore (Article.create article)) articles;
  match Fennec.Accounts.(create_user (current ())) ~username:"vera" ~email:"vera@burrowpost.example" ~password:"correct-horse" () with
  | Ok _ -> ()
  | Error why -> failwith (Fennec.Accounts.string_of_error why)
