(* See phrases.mli. As much of OCaml's lexer as it takes to know which [;;] is one. *)

type t = {
  read : unit -> char option;
  text : Buffer.t; (* the phrase so far *)
  mutable ahead : char option option; (* read, but not taken *)
  mutable last : char; (* the one taken last *)
  mutable line : int;
}

let of_reader read = { read; text = Buffer.create 256; ahead = None; last = ' '; line = 1 }

let peek t =
  match t.ahead with
  | Some c -> c
  | None -> let c = t.read () in t.ahead <- Some c; c

let drop t =
  let c = peek t in
  t.ahead <- None;
  Option.iter (fun c -> t.last <- c; if c = '\n' then t.line <- t.line + 1) c;
  c

let take t = let c = drop t in Option.iter (Buffer.add_char t.text) c; c

let is_named = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' -> true | _ -> false
let rec take_while t is = match peek t with Some c when is c -> ignore (take t); take_while t is | _ -> ()

let name t =
  let from = Buffer.length t.text in
  take_while t (fun c -> is_named c && c <> '\'');
  Buffer.sub t.text from (Buffer.length t.text - from)

let rec until t ending = match take t with Some '\\' -> ignore (take t); until t ending | Some c when c <> ending -> until t ending | _ -> ()

(* after the brace of {|…|}, {id|…|id} or {%rule id|…|id}, which may be one of a record, too *)
let quoted t =
  if peek t = Some '%' then begin
    take_while t (fun c -> c = '%' || c = '.' || is_named c);
    take_while t (fun c -> c = ' ' || c = '\n' || c = '\t')
  end;
  let id = name t in
  let rec inside () =
    match take t with
    | None -> ()
    | Some '|' when name t = id && peek t = Some '}' -> ignore (take t)
    | Some _ -> inside ()
  in
  if peek t = Some '|' then (ignore (take t); inside ())

(* after a quote that begins something: 'c' and '\n', or the 'a of a type *)
let character t =
  match take t with
  | Some '\\' -> ignore (take t); until t '\''
  | _ -> if peek t = Some '\'' then ignore (take t)

(* what may have a [;;] or the end of a comment in it, and has begun with the character just taken; [before] stood before it *)
let rec literal t ~before = function
  | '"' -> until t '"'
  | '{' -> quoted t
  | '\'' when not (is_named before) -> character t
  | '(' when peek t = Some '*' -> ignore (take t); comment t
  | _ -> ()

and comment t =
  let before = t.last in
  match take t with
  | None -> ()
  | Some '*' when peek t = Some ')' -> ignore (take t)
  | Some c -> literal t ~before c; comment t

let rec code t =
  let before = t.last in
  match drop t with
  | None -> ()
  | Some ';' when peek t = Some ';' -> ignore (drop t)
  | Some c -> Buffer.add_char t.text c; literal t ~before c; code t

let rec next t =
  match peek t with
  | None -> None
  | Some (' ' | '\t' | '\r' | '\n') -> ignore (drop t); next t
  | Some _ ->
    let line = t.line in
    Buffer.clear t.text;
    code t;
    match String.trim (Buffer.contents t.text) with "" -> next t | phrase -> Some (line, phrase)

let%fixture all text =
  let at = ref 0 in
  let phrases = of_reader (fun () -> if !at < String.length text then (incr at; Some text.[!at - 1]) else None) in
  let rec go () = match next phrases with Some phrase -> phrase :: go () | None -> [] in
  go ()

let%test "a phrase goes over as many lines as it likes, and the last needs no end" =
  all "let f x =\n  x + 1;;\n\nf 1;; f 2\n;;;;\nf 3\n" = [ (1, "let f x =\n  x + 1"); (4, "f 1"); (4, "f 2"); (6, "f 3") ]

let%test "nothing is no phrase" = all "" = [] && all " \n;;\n" = []

let%test "what looks like an end in a comment, a string or a character is none" =
  List.for_all
    (fun phrase -> all (phrase ^ ";; 1") = [ (1, phrase); (1, "1") ])
    [ {|"a;;b\";;"|}; "{|;;|}"; "{sql|;; |} ;;|sql}"; "{%rule.x sql|;;|sql}"; "(* ;; (* ;; *) \"*)\" ;; *) 1"; {|('"', ';', '\'', '\\', '\034')|};
      "let x' = \"a;;\""; "(fun (x : 'a) -> [ x; x ])"; "(* it isn't \";;\" *) 2"; "{ r with a = 1; b = '}' }" ]

let%test "a phrase is there as soon as its end is written" =
  let written = ref [ 'a'; ';'; ';' ] in
  let phrases = of_reader (fun () -> match !written with c :: rest -> written := rest; Some c | [] -> failwith "it would wait") in
  next phrases = Some (1, "a")
