(* a deal on a den: a title and what it is worth, in whole water-coins. It starts at "sniffing" *)
let access = signed_in
let call ~(den : string) ~(title : string) ~(value : int) me : unit = ignore (Book.add_deal me den title value)
