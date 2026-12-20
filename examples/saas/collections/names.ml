(* What a name may be — a pack, a board, a column, a card's title: trimmed, not blank, not a paragraph.
   The workflows refuse with these words (whoever calls them — a form, a method, a script), and the
   board's inputs say the same before anything is sent. *)

let max_len = 120

let check ~what s =
  let s = String.trim s in
  if s = "" then Error (Printf.sprintf "Give the %s a name" what)
  else if String.length s > max_len then Error (Printf.sprintf "Keep the %s under %d characters" what max_len)
  else Ok s
