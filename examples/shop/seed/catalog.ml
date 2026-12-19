(* The demo catalog — twelve pieces of desert-expedition gear, seeded on first boot (the dev database is
   durable, so this runs once). Each slug has a drawing in seed/art/<slug>.svg; the build turns it into
   the product images (see the root dune). Prices are cents. A few shelves are nearly bare on purpose:
   the back room's low-stock view and the oversell race both have something to show. *)

open Product

let p ?(featured = false) slug name category price stock tagline description =
  { id = ""; slug; name; tagline; description; price; category; stock; featured }

let products =
  [ p ~featured:true "sand-goggles" "Sand Goggles" Eyewear 4_800 14
      "Sealed against the sirocco."
      "Foam-sealed, anti-fog, tinted for the midday glare. The strap is wide enough to stay put when the dunes start to move, and the lenses swap out in seconds.";
    p "night-lenses" "Night-Howl Lenses" Eyewear 6_400 6
      "Starlight, amplified (a little)."
      "Amber lenses that pull contrast out of moonlit sand. For the fox who travels after dark — which is every sensible fox.";
    p ~featured:true "burrow-shovel" "Burrow Shovel" Digging 3_900 22
      "Folds to a paw's length."
      "Tempered steel blade, serrated edge for root and crust, folds three ways. Digs a den, a fire pit, or your truck out of a drift.";
    p "dune-trowel" "Dune Trowel" Digging 1_500 40
      "Small, stubborn, indispensable."
      "One piece of forged aluminium with a hollow grip that doubles as a stake. Weighs less than the sand it moves.";
    p ~featured:true "ember-stove" "Ember Stove" Fire 12_900 1
      "Boils water in a sandstorm."
      "A wind-proof twig stove with a titanium chimney that nests into its own pot. Burns brush, dung or tablets. Our last one on the shelf — and it is a beauty.";
    p "flint-striker" "Flint Striker" Fire 1_200 60
      "Twelve thousand sparks, no fuel."
      "Ferrocerium rod on a lanyard with a scraper that is also a bottle opener. Works wet, works cold, works at the bottom of a canyon.";
    p ~featured:true "howl-whistle" "Night-Howl Whistle" Signals 900 35
      "Heard three dunes away."
      "A pealess three-chamber whistle tuned to cut through wind. The pitch is the same one we use to call the pack home.";
    p "signal-mirror" "Signal Mirror" Signals 2_200 2
      "Flash a plane from forty miles."
      "Glass heliograph with a retro-reflective aiming grid. Tested on low-flying vultures, who did not appreciate it.";
    p ~featured:true "oasis-flask" "Oasis Flask" Water 3_400 18
      "Cold for a day, hot for a night."
      "Double-walled steel, a litre, a lid that is also a cup. The powder coat stays cool to the paw in full sun.";
    p "dew-collector" "Dew Collector" Water 5_600 9
      "Morning water from thin air."
      "A folding condensation sheet and funnel that pulls up to half a litre from a clear desert dawn. Packs to the size of a sandwich.";
    p ~featured:true "dune-tarp" "Dune Tarp" Shelter 8_900 7
      "Shade that does not blow away."
      "Ripstop with sand pockets along every edge — fill them and the tarp stays down in a forty-knot gust. Pitches with two trowels.";
    p "den-bivvy" "Den Bivvy" Shelter 15_900 4
      "A burrow you can roll up."
      "A one-fox bivouac sack with a mesh hood against scorpions and a reflective floor against the cold that comes after sunset." ]

(* seed-if-empty: an existing catalog (and every edit made in the back room) is left alone *)
let seed () = if Product.count [] = 0 then List.iter (fun p -> ignore (Product.create p)) products
