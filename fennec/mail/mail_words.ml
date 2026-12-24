let line = String.map (fun c -> if c < ' ' || c = '\x7f' then ' ' else c)

let contains hay sub =
  let n = String.length sub in
  let rec from i = i + n <= String.length hay && (String.sub hay i n = sub || from (i + 1)) in
  from 0

(* a line of a mail has at most 998 letters, with the name of the header *)
let plain text = String.length text <= 900 && String.for_all (fun c -> c >= ' ' && c <= '~') text && not (contains text "=?")

(* A word has at most 75 letters, and no part of a letter. Between two of them a line may end. *)
let words text =
  let size = String.length text in
  let inside i = i < size && Char.code text.[i] land 0xC0 = 0x80 in
  let rec go from =
    if from >= size then []
    else begin
      let most = min size (from + 39) in
      let upto = ref most in
      while !upto > most - 4 && inside !upto do decr upto done;
      let upto = if inside !upto then most else !upto in
      ("=?UTF-8?B?" ^ Base64.encode_string (String.sub text from (upto - from)) ^ "?=") :: go upto
    end
  in
  String.concat "\r\n " (go 0)

let text it =
  let it = line it in
  if plain it then it else words it

(* ──── tests ──── *)

let%fixture read_ header =
  let word it = Base64.decode_exn (String.sub it 10 (String.length it - 12)) in
  String.concat "" (List.map (fun line -> word (String.trim line)) (String.split_on_char '\n' header))

let%test_unit "it is read as it was written, and no line is too long" =
  Hunt_unit.check "plain letters stay" (text "Your order 17 (paid)" = "Your order 17 (paid)");
  let long = String.concat " " (List.init 60 (fun i -> Printf.sprintf "Grüße №%d 🦊" i)) in
  List.iter
    (fun it ->
      let header = text it in
      Hunt_unit.check_eq it ~expected:it ~got:(read_ header);
      List.iter (fun line -> Hunt_unit.check (it ^ ": the length of a line") (String.length (String.trim line) <= 75)) (String.split_on_char '\n' header);
      List.iter (fun line -> Hunt_unit.check (it ^ ": whole letters") (String.is_valid_utf_8 (read_ line))) (String.split_on_char '\n' header))
    [ "Café"; "=?UTF-8?B?eA==?="; long; String.make 2000 'x' ];
  Hunt_unit.check_eq "what is no UTF-8 stays what it is" ~expected:(String.make 100 '\x80') ~got:(read_ (text (String.make 100 '\x80')))
