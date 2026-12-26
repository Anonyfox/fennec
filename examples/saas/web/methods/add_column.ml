(* a new column at the right end of a board *)
let access = signed_in
let call ~(board : string) ~(name : string) me : unit = ignore (Boards.add_column me board name)
