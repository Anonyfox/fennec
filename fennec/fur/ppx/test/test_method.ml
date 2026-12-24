(* A file of web/methods/: what is a method, and what is told about one that is none. (What of it the browser gets:
   test_browser_copy.) *)

open Compiled

let both text = [ on_the_server Method "web/methods/add_note.mlx" text; in_the_browser Method "web/methods/add_note.mlx" text ]
let is_told ~that text = List.for_all (fun told -> is_refused told && contains told that) (both text)
let is_fine text = List.for_all (fun compiled -> not (is_refused compiled)) (both text)
let by_hand = {|Pulse.method_ "add_note" ~args:(Sift.a1 Sift.string) ~result:Sift.unit ~server:(fun _ text -> Note.add text) ()|}

let%test "a typed function and a call of Pulse.method_ are methods" =
  is_fine "let add_note (text : string) : unit = Note.add text"
  && is_fine ("let add_note = " ^ by_hand)
  && is_fine ("let add_note : (string, unit) Method.t = (" ^ by_hand ^ ")")

let%test "a method that does not say what it returns is told, with the way to write it" =
  List.for_all
    (is_told ~that:"annotate what this method returns — the wire contract is derived from the signature, as in `let add_note (text : string)")
    [ "let add_note (text : string) = Note.add text"; "let add_note text = Note.add text"; "let add_note = function text -> Note.add text" ]

let%test "a file without the method of its name is told" =
  List.for_all
    (is_told ~that:"a file of web/methods/ has the method of its name")
    [ "let addnote (text : string) : unit = Note.add text"; "let longest = 500"; "module M = struct let add_note (text : string) : unit = () end" ]

let%test "anything else under its name is told, since nobody knows which part of it is the server's" =
  List.for_all
    (is_told ~that:"a method is written as a function")
    [ "let add_note = Helpers.declare handler"; "let add_note = let n = ref 0 in fun (text : string) : unit -> incr n"; "let add_note = M.add_note" ]

let%test "a method stands by itself, and there is one" =
  is_told ~that:"without `rec` and `and`" "let rec add_note (text : string) : unit = add_note text"
  && is_told ~that:"without `rec` and `and`" "let add_note (text : string) : unit = () and other = 1"
  && is_told ~that:"this is a second `add_note`" "let add_note (text : string) : unit = () let add_note (text : string) : unit = ()"

let%test "a guard, a guess or a limit that nothing would run is told" =
  let authorize = "let%authorize add_note text = ignore (Pulse.signed_in ())\n" in
  is_fine (authorize ^ "let add_note (text : string) : unit = Note.add text")
  && is_told ~that:"put it into ~server" (authorize ^ "let add_note = " ^ by_hand)
  && is_told ~that:"put it into ~stub" ("let%optimistic add_note text = Note.add text let add_note = " ^ by_hand)
  && is_told ~that:"nothing would charge it" ("let[@limit 1, 1.] add_note = " ^ by_hand)
  && is_told ~that:"under the same name" "let%authorize add text = () let add_note (text : string) : unit = Note.add text"
  && is_told ~that:"a method has one let%authorize" (authorize ^ authorize ^ "let add_note (text : string) : unit = Note.add text")

let%test "a limit that is none, or that would let nobody in, is told" =
  let limited rule = "let[@limit " ^ rule ^ "] add_note (text : string) : unit = Note.add text" in
  is_fine (limited "1, 1.")
  && is_told ~that:"would let nobody call this method" (limited "0, 1.")
  && is_told ~that:"write a method's rate limit as [@limit burst, per_second]" (limited "10")

let%test "a guard sees what stands above it, also what stands below the method" =
  let server =
    on_the_server Method "web/methods/add_note.mlx"
      {|let above = 1 let add_note (text : string) : unit = Note.add text let between = "empty" let%authorize add_note text = check between text let below = 2|}
  in
  let place part = Hunt_unit.contains (List.hd (Str.split (Str.regexp_string "let add_note") server)) part in
  place "let above" && place "let between" && (not (place "let below")) && contains server "let below"

let%test "a plain .ml is a helper of the server's, also when it is named like its function" =
  contains (on_the_server Method "web/methods/slugify.ml" "let slugify (title : string) : string = String.trim title") "let slugify (title : string)"

let () = exit (Hunt_unit.run ())
