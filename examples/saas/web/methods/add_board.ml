(* Opens another board in the pack, and answers its id, so that the tool can go there. The plan decides whether there may be one: the
   refusal comes back in the plan's own words. *)
let access = signed_in
let call ~(pack : string) ~(name : string) me : string = (fst (Boards.open_board me pack name)).id
