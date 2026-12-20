(* The demo book (development only — see the dune file). Local throwaway accounts, all with the password
   "open-sesame":

     mara — manager: the whole book, reassigns, imports
     rumi — rep: the North Rim and the Red Canyon
     kit  — rep: the Salt Flats, the Oasis Belt, the Dune Sea
     ash  — viewer: reads the whole book, changes nothing

   36 dens with their people and deals, a few notes, and four deals quiet for over two weeks (the morning
   nudge has something to say). Seeded once, when the book is empty (the dev database is durable), through
   the same workflows the app runs — so the seed is also a smoke test of them. Deterministic: the same book
   every time. *)

module Pulse = Fennec_pulse_app

let password = "open-sesame"
let day = Fur.Time.days 1

let hire handle role = (Staffing.hire (handle, handle ^ "@burrowbook.example", password, role)).id

let firsts = [| "Iska"; "Oren"; "Tamsin"; "Vash"; "Pell"; "Ysa"; "Corin"; "Lio"; "Mire"; "Sefa"; "Dunn"; "Arlo" |]
let lasts = [| "Vell"; "Sabe"; "Rask"; "Marr"; "Quill"; "Tor"; "Ashby"; "Fenn"; "Kale"; "Drum" |]
let titles = [| "Quartermaster"; "Buyer"; "Den mother"; "Stores"; "Owner"; "Trail boss" |]

(* name, region, size, tags *)
let book =
  [ ("Den of Thorns", "North Rim", Den.Warren, "rope; lamps"); ("Cinder Burrow", "North Rim", Den.Burrow, "lamps");
    ("High Ledge Lodge", "North Rim", Den.Colony, "water; rope"); ("Owl Crag", "North Rim", Den.Burrow, "");
    ("Frost Gap", "North Rim", Den.Warren, "blankets"); ("Pinewind Hollow", "North Rim", Den.Colony, "lamps; oil");
    ("Rust Arch", "Red Canyon", Den.Warren, "rope"); ("Ochre Steps", "Red Canyon", Den.Burrow, "water");
    ("Canyon Hearth", "Red Canyon", Den.Colony, "oil; lamps"); ("Redrock Rest", "Red Canyon", Den.Burrow, "");
    ("Ember Notch", "Red Canyon", Den.Warren, "blankets; water"); ("Bluff Kitchen", "Red Canyon", Den.Colony, "spice");
    ("Salt Cellar", "Salt Flats", Den.Warren, "salt; water"); ("White Mile", "Salt Flats", Den.Burrow, "salt");
    ("Crystal Pan", "Salt Flats", Den.Colony, "glass"); ("Brine Well", "Salt Flats", Den.Burrow, "water");
    ("Flatline Depot", "Salt Flats", Den.Warren, "rope; salt"); ("Glare House", "Salt Flats", Den.Colony, "lamps");
    ("Mirage Inn", "Oasis Belt", Den.Colony, "water; spice"); ("Palm Hollow", "Oasis Belt", Den.Warren, "water");
    ("Green Spring", "Oasis Belt", Den.Burrow, "seeds"); ("Datewood Den", "Oasis Belt", Den.Warren, "spice; oil");
    ("Shade Court", "Oasis Belt", Den.Colony, "blankets"); ("Reed Hollow", "Oasis Belt", Den.Burrow, "");
    ("Dune Sea Post", "Dune Sea", Den.Colony, "rope; water"); ("Shifting Hall", "Dune Sea", Den.Warren, "lamps");
    ("Windscour Den", "Dune Sea", Den.Burrow, "blankets"); ("Crest Burrow", "Dune Sea", Den.Burrow, "water");
    ("Long Shadow", "Dune Sea", Den.Warren, "oil"); ("Sandglass Keep", "Dune Sea", Den.Colony, "glass; lamps");
    ("Twin Hollows", "North Rim", Den.Warren, "rope"); ("Copperback", "Red Canyon", Den.Burrow, "lamps");
    ("Lowsun Camp", "Salt Flats", Den.Burrow, "water"); ("Moonwell", "Oasis Belt", Den.Colony, "water; seeds");
    ("Drift Lodge", "Dune Sea", Den.Warren, "blankets"); ("Hearthstone", "North Rim", Den.Colony, "oil; spice") ]

let deal_titles = [| "Lamp oil, winter run"; "Rope & pitons"; "Water casks"; "Blanket bales"; "Spice crate"; "Glass panes" |]

let seed () =
  if Staff.count [] = 0 then begin
    let mara = hire "mara" Staff.Manager in
    let rumi = hire "rumi" Staff.Rep in
    let kit = hire "kit" Staff.Rep in
    ignore (hire "ash" Staff.Viewer);
    let owner_of region i =
      if i mod 7 = 6 then mara else match region with "North Rim" | "Red Canyon" -> rumi | _ -> kit
    in
    (* the history is played through the workflows AS OF the moment each thing happened (Schedule.as_of),
       so every timestamp they and their reactions write — a den's created/updated, a deal's last touch, the
       timeline's lines — tells the same believable story: dens opened over the past weeks, deals moving
       since, a busy last few days *)
    let now = Pulse.Schedule.now () in
    let hour = 3600. in
    let at t f = Pulse.Schedule.as_of t f in
    List.iteri
      (fun i (name, region, size, tags) ->
        let owner = owner_of region i in
        let opened = now -. (float_of_int (27 + (i * 7 mod 20)) *. day) +. (float_of_int (i * 5 mod 8) *. hour) in
        let den, _ =
          at opened (fun () ->
              Book.add_den (mara, name, region, size, tags, Printf.sprintf "+1 555 %04d" (1000 + (i * 37 mod 9000)), owner))
        in
        let fox k =
          let first = firsts.((i + k) mod Array.length firsts) and last = lasts.((i * 3 + k) mod Array.length lasts) in
          at (opened +. (float_of_int (k + 1) *. hour)) (fun () ->
              ignore
                (Book.add_fox
                   (owner, den.id, first ^ " " ^ last,
                    String.lowercase_ascii first ^ "@" ^ String.lowercase_ascii (String.concat "" (String.split_on_char ' ' name)) ^ ".example",
                    titles.((i + k) mod Array.length titles))))
        in
        fox 0;
        if i mod 3 = 0 then fox 1;
        (* deals: most dens have one, every fourth has two; stages spread across the pipeline. [quiet] is how
           long since anyone touched it — four open deals are past the 14 days the morning nudge watches *)
        let deals = if i mod 5 = 4 then 0 else if i mod 4 = 0 then 2 else 1 in
        for k = 0 to deals - 1 do
          let stage = List.nth Deal.stages ((i + (2 * k)) mod 5) in
          let quiet = if List.mem i [ 2; 11; 17; 25 ] && k = 0 then float_of_int (16 + (i mod 9)) *. day else float_of_int (i mod 11) *. day in
          let touched = now -. quiet -. (float_of_int ((i + k) * 3 mod 7) *. hour) in
          let d, _ =
            at (if stage = Sniffing then touched else touched -. (2. *. day)) (fun () ->
                Book.add_deal (owner, den.id, deal_titles.((i + k) mod Array.length deal_titles), 400 + ((i * 137 + (k * 911)) mod 4800)))
          in
          if stage <> Sniffing then at touched (fun () -> ignore (Book.move_deal (owner, d.id, stage)))
        done)
      book;
    let note handle den ago text =
      let uid = if handle = "rumi" then rumi else if handle = "kit" then kit else mara in
      match Den.find_one Den.([%q name = den]) with
      | Some d -> at (now -. ago) (fun () -> ignore (Book.add_note (uid, d.id, text)))
      | None -> ()
    in
    note "rumi" "Den of Thorns" (3. *. day) "Visited with **Iska** — they want the *winter* lamp oil early.\n- 40 casks\n- delivery before the first frost";
    note "mara" "Den of Thorns" (2. *. day +. (5. *. hour)) "Pricing ok'd up to `12%` off. Catalogue: https://burrowbook.example/catalogue";
    note "kit" "Mirage Inn" (20. *. hour) "Oren is switching suppliers in spring — keep warm."
  end
