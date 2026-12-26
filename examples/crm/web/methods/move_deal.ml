(* A deal to another stage of the pipeline. The browser moves the card the instant it is dropped. Every colleague who can see the deal sees it
   move when the server commits, and the den's timeline gets the line. *)
let access = signed_in
let call ~(deal : string) ~(stage : Deal.stage) me : unit = ignore (Book.move_deal me deal stage)

let optimistic ~deal ~stage =
  match Deal.find_one Deal.([%q id = deal]) with Some d -> ignore (Deal.save { d with stage; touched_at = Fur.now () }) | None -> ()
