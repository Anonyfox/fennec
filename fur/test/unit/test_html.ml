open Fur

let%test_unit "escape text" =
  Hunt_unit.check_eq "escape text"
    ~expected:"&lt;a&amp;&quot;b&gt;" ~got:(to_html (text "<a&\"b>"))

let%test_unit "attr escape" =
  Hunt_unit.check_eq "attr escape"
    ~expected:{|<div class="x"></div>|} ~got:(to_html (h "div" [attr "class" "x"] []))

let%test_unit "void self-close" =
  Hunt_unit.check_eq "void self-close"
    ~expected:"<input/>" ~got:(to_html (h "input" [] []))

let%test_unit "handlers omitted in ssr" =
  Hunt_unit.check_eq "handlers omitted in ssr"
    ~expected:"<button>go</button>" ~got:(to_html (h "button" [on "click" (fun () -> ())] [text "go"]))

let%test_unit "fragment concats" =
  Hunt_unit.check_eq "fragment concats"
    ~expected:"ab" ~got:(to_html (frag [text "a"; text "b"]))

(* what is no child is refused, whatever it looks like in memory *)
type a_fox = { name : string; age : int } [@@warning "-69"]
type looks_like = L0 of int | L1 of string | L2 of string * int * int * int | L3 of string list | L4 of a_fox

let%test_unit "a child that is no text, number or markup is refused, and says what it is" =
  let refused what x =
    match node x with
    | v -> Hunt_unit.fail ("it became " ^ to_html v)
    | exception Invalid_argument why -> Hunt_unit.check ("it says: " ^ what) (Hunt_unit.contains why what)
  in
  refused "a record" { name = "vixen"; age = 3 };
  refused "a record" ("den", 4, 2);
  refused "a record" [| 1; 2 |];
  refused "a record" ([||] : int array);
  refused "a record" (L1 "<script>");
  refused "a record" (L2 ("b", 0, 0, 0));
  refused "a record" (L3 [ "b" ]);
  refused "a record" (L4 { name = ""; age = 0 });
  refused "a Some" (Some 3);
  refused "a Some" (Some { name = "vixen"; age = 3 });
  refused "a Some" (L0 1);
  refused "a function" (fun x -> x + 1);
  refused "an int64" 3L;
  refused "a record" [ { name = "vixen"; age = 3 } ]

let%test_unit "a list of texts, numbers and markup is a child" =
  Hunt_unit.check_eq "numbers" ~expected:"12" ~got:(to_html (node [ 1; 2 ]));
  Hunt_unit.check_eq "texts, escaped" ~expected:"a&lt;" ~got:(to_html (node [ "a"; "<" ]));
  Hunt_unit.check_eq "lists in it" ~expected:"abc" ~got:(to_html (node [ [ text "a" ]; [ text "b"; text "c" ] ]));
  let all = [ text "a"; h "b" [] [] ] in
  Hunt_unit.check "nothing is copied" (match node all with Fragment (_, l) -> l == all | _ -> false)

let%test "a number as markup has it" =
  List.map number_text [ 3.; -0.; 1e9; 123456789012.; -4. ] = [ "3"; "0"; "1000000000"; "123456789012"; "-4" ]
  && List.for_all (fun f -> number_text f = Printf.sprintf "%.12g" f) [ 2.5; 0.05; -0.007; 19.99; 0.1 +. 0.2; 999999.999; 1234567.125; 1. /. 3.; 1e-9; -12.34 ]

let%test "an int, too" = List.for_all (fun n -> int_text n = string_of_int n) [ 0; 9; 10; 99; 100; 12345; -1; -120; max_int; min_int ]

let%test "a number has the digits that printf gives it" =
  List.for_all (fun i -> let f = float ((i * 7919) - 40_000_000) /. 1000. in f = 0. || number_text f = Printf.sprintf "%.12g" f) (List.init 10_000 Fun.id)

let%test_unit "node coerces a vnode list to one fragment (the head-share footgun, closed)" =
  Hunt_unit.check_eq "node list -> fragment"
    ~expected:"ab" ~got:(to_html (node [ text "a"; text "b" ]))

let%test_unit "node passes a single vnode through, still coerces scalars to text" =
  Hunt_unit.check_eq "node vnode passthrough" ~expected:"<x>" ~got:(to_html (node (raw "<x>")));
  Hunt_unit.check_eq "node int" ~expected:"7" ~got:(to_html (node 7));
  Hunt_unit.check_eq "node string" ~expected:"hi" ~got:(to_html (node "hi"))

let%test_unit "adjacent text coalesces" =
  Hunt_unit.check_eq "adjacent text coalesces"
    ~expected:"<p>xy</p>" ~got:(to_html (h "p" [] [text "x"; text "y"]))

let%test_unit "raw passthrough" =
  Hunt_unit.check_eq "raw passthrough"
    ~expected:"<x>" ~got:(to_html (raw "<x>"))

let%test_unit "doctype" =
  Hunt_unit.check_eq "doctype"
    ~expected:"<!doctype" ~got:(String.sub (document (h "html" [] [])) 0 9)

let%test "numbers render as markup writes them: in text and in an SVG attribute" =
  let t = function Text s -> s | _ -> "?" in
  t (node 3.) = "3" && t (node 2.5) = "2.5" && t (node 7) = "7" && t (node (-0.125)) = "-0.125"
  && num 12 = "12" && num 0.5 = "0.5" && num 40. = "40" && num "50%" = "50%" && num (1. /. 3.) = "0.333333333333"

let%test "a special character is escaped wherever it stands" =
  let one_by_one s =
    String.concat "" (List.map (function '<' -> "&lt;" | '>' -> "&gt;" | '&' -> "&amp;" | '"' -> "&quot;" | c -> String.make 1 c) (List.of_seq (String.to_seq s)))
  in
  List.for_all
    (fun code ->
      let c = Char.chr code in
      List.for_all (fun (before, after) -> let s = String.make before 'a' ^ String.make 1 c ^ String.make after '\xe9' in escape s = one_by_one s)
        [ (0, 0); (0, 7); (3, 4); (7, 0); (7, 9); (8, 8); (12, 3); (17, 20) ])
    (List.init 256 Fun.id)
  && escape "<<\"&>>\"&<a" = one_by_one "<<\"&>>\"&<a"
