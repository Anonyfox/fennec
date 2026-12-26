let is_word = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true
  | _ -> false

let split_camel s =
  let b = Buffer.create (String.length s + 8) in
  String.iteri
    (fun i c ->
      if
        i > 0
        && c >= 'A'
        && c <= 'Z'
        &&
        match s.[i - 1] with
        | 'a' .. 'z' | '0' .. '9' -> true
        | _ -> false
      then Buffer.add_char b ' ';
      Buffer.add_char b c)
    s;
  Buffer.contents b

let normalize_char = function
  | '_' | '-' | '/' | ':' | '(' | ')' | '[' | ']' | '{' | '}' | ',' | ';' | '.' -> ' '
  | c when is_word c -> Char.lowercase_ascii c
  | _ -> ' '

(* words that carry no task meaning; a string match compiles to a decision tree, not a list scan *)
let stop_word = function
  | "a" | "an" | "and" | "the" | "to" | "for" | "of" | "in" | "on" | "with" | "from" | "my" | "do" | "i" | "how"
  | "where" | "what" | "build" | "make" | "add" | "use" | "when" | "choose" | "vs" | "versus" | "is" | "are" | "be" | "it" | "its" | "this"
  | "that" | "by" ->
    true
  | _ -> false

(* English phrasal verbs of identity fold to the one word identifiers spell: "log in" / "sign in" /
   "sign-in" / "signin" → login, "log out" / "sign out" → logout, "sign up" → signup, "set up" → setup
   (configure — never the verb [set] of a value) — so "log a user in"
   meets [password_login_paw] and a doc's "sign-in" alike. Folded before stop words drop the particle. *)
let rec fold_phrasal = function
  (* the participle is a STATE ("only signed-in users"), the verb an ACTION ("log a user in") *)
  | ("logged" | "signed") :: "in" :: rest -> "signedin" :: fold_phrasal rest
  | ("log" | "logs" | "logging" | "sign" | "signs" | "signing") :: "in" :: rest -> "login" :: fold_phrasal rest
  | ("log" | "logs" | "logged" | "logging" | "sign" | "signs" | "signed" | "signing") :: "out" :: rest -> "logout" :: fold_phrasal rest
  | ("sign" | "signs" | "signed" | "signing") :: "up" :: rest -> "signup" :: fold_phrasal rest
  | ("set" | "sets" | "setting") :: "up" :: rest -> "setup" :: fold_phrasal rest
  (* the separable form, particle last: "log a user in", "sign them out" *)
  | ("log" | "sign") :: x :: [ ("in" | "out") as p ] -> (if p = "in" then "login" else "logout") :: [ x ]
  | ("log" | "sign") :: x :: y :: [ ("in" | "out") as p ] -> (if p = "in" then "login" else "logout") :: [ x; y ]
  | "signin" :: rest -> "login" :: fold_phrasal rest
  | "signout" :: rest -> "logout" :: fold_phrasal rest
  | x :: rest -> x :: fold_phrasal rest
  | [] -> []

(* [sub_at s i needle] — does [needle] occur in [s] at [i]: String.sub s i m = needle without the
   allocation (the ranker asks it at every position of every candidate's text) *)
let sub_at s i needle =
  let m = String.length needle in
  i >= 0 && i + m <= String.length s
  &&
  let rec go k = k = m || (String.unsafe_get s (i + k) = String.unsafe_get needle k && go (k + 1)) in
  go 0

(* [contains ~needle hay] — [needle] occurs in [hay] *)
let contains ~needle hay =
  let n = String.length needle and h = String.length hay in
  let rec scan i = i + n <= h && (sub_at hay i needle || scan (i + 1)) in
  n = 0 || scan 0

(* [icontains ~needle hay] — the same, ignoring ASCII case; no lowercased copy of [hay] is made *)
let icontains ~needle hay =
  let needle = String.lowercase_ascii needle in
  let n = String.length needle and h = String.length hay in
  let at i =
    let rec go k = k = n || (Char.lowercase_ascii (String.unsafe_get hay (i + k)) = String.unsafe_get needle k && go (k + 1)) in
    go 0
  in
  let rec scan i = i + n <= h && (at i || scan (i + 1)) in
  n = 0 || scan 0

let%test "sub_at / contains / icontains find what String.sub would, without copying" =
  sub_at "Pulse.publish" 6 "publish" && (not (sub_at "Pulse.publish" 7 "publish")) && not (sub_at "ab" 1 "bc")
  && contains ~needle:"not stable" "this is not stable" && not (contains ~needle:"Not" "not")
  && icontains ~needle:"Publish" "Pulse.PUBLISH c" && (not (icontains ~needle:"xyz" "Pulse")) && icontains ~needle:"" ""

(* A light suffix stemmer, applied alike to tasks and to the index, so inflections meet: "placed" and
   [place_order], "runs" and "run", "queries" and "query", "scheduling" and [schedule]. Suffixes come off
   (-ing, -ied/-ies, -ed, a plural -s), a doubled final consonant left by them is undoubled ("running"),
   a final silent -e goes ("place" / "placed" → "plac") and a final -y turns -i ("query" / "queries" →
   "queri", as "cookie" / "cookies" → "cooki"). Words of four letters or fewer keep their
   form beyond a plural -s, so short identifiers stay recognizable. *)
let stem w =
  let n = String.length w in
  let ends suf = sub_at w (n - String.length suf) suf in
  let cut k = String.sub w 0 (n - k) in
  let undouble s =
    let m = String.length s in
    if m > 3 && s.[m - 1] = s.[m - 2] && (match s.[m - 1] with 'b' | 'd' | 'g' | 'm' | 'n' | 'p' | 'r' | 't' -> true | _ -> false)
    then String.sub s 0 (m - 1) else s
  in
  (* a suffix comes off only a stem that keeps a vowel: "string" and "bring" are words, not inflections,
     and "https" is not the plural of "http" *)
  let has_vowel s = String.exists (function 'a' | 'e' | 'i' | 'o' | 'u' | 'y' -> true | _ -> false) s in
  let w =
    if n > 5 && ends "ing" && has_vowel (cut 3) then undouble (cut 3)
    else if n > 4 && (ends "ies" || ends "ied") then cut 3 ^ "i"
    else if n > 4 && ends "ed" && (not (ends "eed")) && has_vowel (cut 2) then undouble (cut 2)
    else if n > 3 && ends "s" && not (ends "ss" || ends "us" || ends "is") && has_vowel (cut 1) then cut 1
    else w
  in
  let m = String.length w in
  if m > 3 && w.[m - 1] = 'e' then String.sub w 0 (m - 1)
  else if m > 3 && w.[m - 1] = 'y' then String.sub w 0 (m - 1) ^ "i"
  else w

(* one concept, one token: "email" / "e-mail" and [Mail] name the same thing, as "parameter" and [param] *)
let rec fold_synonyms = function
  | "e" :: "mail" :: rest -> "mail" :: fold_synonyms rest
  | "email" :: rest -> "mail" :: fold_synonyms rest
  (* "parameter" is spelled [param] in every identifier: "query parameter" names [Paw.query]'s params *)
  | "parameter" :: rest -> "param" :: fold_synonyms rest
  (* the noun names what the verb registers: a publication is what [publish] declares *)
  | "publication" :: rest -> "publish" :: fold_synonyms rest
  | "subscription" :: rest -> "subscrib" :: fold_synonyms rest
  (* "enforce HTTPS" is what [Force_https] does: identifiers say force *)
  | "enforc" :: rest -> "forc" :: fold_synonyms rest
  (* identifiers abbreviate: [req_header] is the request header *)
  | "req" :: rest -> "request" :: fold_synonyms rest
  | x :: rest -> x :: fold_synonyms rest
  | [] -> []

(** [code_words s] — the words of CODE: split and stemmed like {!words}, but no word dropped and no
    phrase folded. An identifier's every word names it: [Paw.use] is "paw use", where task prose drops
    "use" as filler. *)
let code_words s =
  s |> split_camel |> String.map normalize_char |> String.split_on_char ' ' |> List.filter (( <> ) "")
  |> List.map stem
  |> List.filter (( <> ) "")

let%test "code keeps the words prose drops" =
  code_words "Paw.use (Paw.Logger.make ())" = [ "paw"; "use"; "paw"; "logger"; "mak" ]

(* the raw tokens of [s], in order, in ONE pass: the runs of ASCII letters and digits, lowercased, also
   split where a capital follows a lowercase letter or a digit ([setCookie] → set cookie). Exactly what
   [split_camel] → [normalize_char] → split on spaces yields, without copying the text three times — the
   whole index is tokenized on every query, so this is discover's hot path. *)
let raw_tokens s =
  let n = String.length s in
  let alnum = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' -> true | _ -> false in
  let token i j =
    let b = Bytes.create (j - i) in
    for k = i to j - 1 do Bytes.unsafe_set b (k - i) (Char.lowercase_ascii (String.unsafe_get s k)) done;
    Bytes.unsafe_to_string b
  in
  let camel_break k = match String.unsafe_get s k with
    | 'A' .. 'Z' -> (match String.unsafe_get s (k - 1) with 'a' .. 'z' | '0' .. '9' -> true | _ -> false)
    | _ -> false
  in
  (* backwards, so the list comes out in order with no reversal *)
  let rec go j acc =
    (* [j] is one past a token's last char (or a gap) *)
    if j <= 0 then acc
    else if not (alnum (String.unsafe_get s (j - 1))) then go (j - 1) acc
    else
      let rec start i = if i > 0 && alnum (String.unsafe_get s (i - 1)) && not (camel_break i) then start (i - 1) else i in
      let i = start (j - 1) in
      go i (token i j :: acc)
  in
  go n []

let%test "the one-pass tokenizer splits like camel-split + char-map + split" =
  let reference s = s |> split_camel |> String.map normalize_char |> String.split_on_char ' ' |> List.filter (( <> ) "") in
  List.for_all (fun s -> raw_tokens s = reference s)
    [ ""; "   "; "a"; "setCookie"; "Paw.Session.make ()"; "HTTPServer"; "x1Y"; "a_b-c/d:e"; "caf\xc3\xa9 ok";
      "ABC"; "aB"; "1A"; "_Leading"; "trailing_"; "{!Conn.set_cookie}"; "e-mail sign-in"; "MixedCASEWords9x" ]

(* the standard table for string keys: laid out and iterated exactly as [Hashtbl]'s own, but keys are
   compared as strings, where the generic table calls the polymorphic compare *)
module Table = Hashtbl.Make (struct type t = string let equal = String.equal let hash (s : string) = Hashtbl.hash s end)

(* the stem of a word, computed once per process: the index repeats its vocabulary millions of times *)
let stem_memo : string Table.t = Table.create 16384
let stem_once w =
  match Table.find_opt stem_memo w with
  | Some x -> x
  | None -> let x = stem w in if Table.length stem_memo < 200_000 then Table.replace stem_memo w x; x

let words_uncached s =
  let rec stems = function
    | [] -> []
    | w :: rest -> if stop_word w then stems rest else stem_once w :: stems rest
  in
  raw_tokens s |> fold_phrasal |> stems |> fold_synonyms |> List.filter (fun w -> w <> "" && not (stop_word w))

let%test "words: phrasal, stop words, stems and synonyms hold through the fast path" =
  words_uncached "Sign in with your e-mail, then log a user in" = [ "login"; "your"; "mail"; "then"; "login"; "user" ]

(* string-keyed: lookups compare with String.equal (a memcmp), not polymorphic compare — the cache
   is hit for every doc and evidence text on every query, so this is the discover hot path *)
module Cache = Hashtbl.Make (struct
  type t = string

  let equal = String.equal

  (* O(1) whatever the length: the keys include whole evidence windows (kilobytes), and hashing every
     byte of 30 MB of them was a visible share of a query. Length + head + tail tell them apart; a
     collision only costs a [String.equal]. *)
  let hash s =
    let n = String.length s in
    if n <= 64 then Hashtbl.hash s
    else
      (* eight bytes at a time, and no copy of them *)
      let mix h at = let h = (h lxor Int64.to_int (String.get_int64_le s at)) * 0x1E3779B97F4A7C15 in h lxor (h lsr 29) in
      let ends = mix (mix (mix (mix n 0) 8) 16) 24 and middle = n / 2 in
      let ends = mix (mix (mix (mix ends (n - 32)) (n - 24)) (n - 16)) (n - 8) in
      mix (mix ends middle) (middle + 8) land max_int
end)

let words_cache : string list Cache.t = Cache.create 4096

(* [mem w ws] — is word [w] among [ws]: List.mem without polymorphic compare *)
let mem w ws =
  let n = String.length w in
  (* length and first byte first: most words differ there, and the full compare is a C call *)
  let rec go = function
    | [] -> false
    | x :: xs -> (String.length x = n && (n = 0 || String.unsafe_get x 0 = String.unsafe_get w 0) && String.equal w x) || go xs
  in
  go ws

(* The long texts of the index arrive already taken apart: each word of theirs is a number, four bytes of a string, and stands once in the
   vocabulary. So a query neither tokenizes them nor looks their words up. *)
type prepared = { vocabulary : string array; texts : (string * string) array }

let prepare texts =
  let numbers = Cache.create 65536 and vocabulary = ref [] in
  let number w =
    match Cache.find_opt numbers w with
    | Some n -> n
    | None -> let n = Cache.length numbers in Cache.add numbers w n; vocabulary := w :: !vocabulary; n
  in
  let numbered text =
    let b = Buffer.create 64 in
    List.iter (fun w -> Buffer.add_int32_le b (Int32.of_int (number w))) (words_uncached text);
    (text, Buffer.contents b)
  in
  let texts = Array.of_list (List.map numbered texts) in
  { vocabulary = Array.of_list (List.rev !vocabulary); texts }

let vocabulary = ref [||]

(* those of the vocabulary first, and behind them the words that only a query or a short text has *)
let numbers : int Cache.t ref = ref (Cache.create 16384)

let preloaded : string Cache.t ref = ref (Cache.create 1)

(* each text is there once, and the table has its size from the start: to grow, it would hash them all again *)
let preload { vocabulary = all; texts } =
  let table = Cache.create (Array.length texts) in
  Array.iter (fun (text, numbers) -> Cache.add table text numbers) texts;
  let of_words = Cache.create (2 * Array.length all) in
  Array.iteri (fun n w -> Cache.add of_words w n) all;
  vocabulary := all;
  numbers := of_words;
  preloaded := table

let number_at numbers i = Int32.to_int (String.get_int32_le numbers (4 * i))
let numbers_in numbers = List.init (String.length numbers / 4) (number_at numbers)

let words s =
  match Cache.find_opt words_cache s with
  | Some words -> words
  | None ->
    let known = Cache.find_opt !preloaded s in
    let words = match known with Some numbers -> List.map (Array.get !vocabulary) (numbers_in numbers) | None -> words_uncached s in
    if Option.is_some known || Cache.length words_cache < 20000 then Cache.add words_cache s words;
    words

let%test "normalizes camel and snake" =
  words "Basic_auth SessionCookie" = [ "basic"; "auth"; "session"; "cooki" ]

let%test "enforce means force" = words "enforce https" = words "force https"
let%test "req is request" = words "req_header" = words "request header"

let%test "identity phrasal verbs fold to the word identifiers spell" =
  words "log a user in" = [ "login"; "user" ] && words "log the request in json" = [ "log"; "request"; "json" ] && words "sign-in page" = [ "login"; "pag" ]
  && words "password_login_paw" = [ "password"; "login"; "paw" ] && words "sign out, then sign up" = [ "logout"; "then"; "signup" ]
  && words "signed-in users" = [ "signedin"; "user" ] && words "a logged in user" = [ "signedin"; "user" ]
  && words "when a user signs up" = [ "user"; "signup" ] && words "logs in" = [ "login" ]
  && words "set up https" = [ "setup"; "https" ] && words "setting up TLS" = [ "setup"; "tls" ]

let%test "inflections meet at one stem" =
  let same a b = words a = words b in
  same "placed" "place" && same "runs" "run" && same "queries" "query" && same "scheduling" "schedule"
  && same "running" "run" && same "cookies" "cookie" && words "string" = [ "string" ] && words "speed" = [ "speed" ] && words "https" = [ "https" ] && same "sending" "send" && same "status" "status"
  && same "class" "class" && same "e-mail" "mail" && same "emails" "mail" && same "parameters" "params" && same "publications" "publish" && same "subscription" "subscribe" && same "type" "typed" && same "types" "type"

let%test "keeps acronyms as words" =
  words "HTTP SSR DDP" = [ "http"; "ssr"; "ddp" ]

(** [words_of texts] — the words of several texts, each tokenized (or found) on its own: a slot built of
    fields is the union of the fields' words, so a long field's words are never recomputed because it
    was joined to a short one. *)
let words_of texts = List.concat_map words texts

let%test "prepared words agree with tokenizing" =
  let texts = [ "Sign the session cookie with the app secret"; ""; "a cookie, and a cookie" ] in
  let { vocabulary; texts = prepared } = prepare texts in
  Array.to_list (Array.map (fun (text, numbers) -> (text, List.map (Array.get vocabulary) (numbers_in numbers))) prepared)
  = List.map (fun text -> (text, words_uncached text)) texts

let%test "the words of several texts" =
  let text = "Sign the session cookie with the app secret" in
  words_of [ "Paw.Session"; text ] = [ "paw"; "session" ] @ words_uncached text

(** [memo table id fields] — [words_of (fields ())], computed once per [id] (an item's or evidence's): a
    slot's words are found again by its short id, never by re-hashing its long text *)
(* an entry's words, kept for every later query. Each distinct word has a number, and a bag is its
   numbers in order: membership is a binary search over ints, with no string compared (the ranker asks
   it for every term of every candidate) *)
module Bag = struct
  type t = int array

  let number w =
    match Cache.find_opt !numbers w with
    | Some n -> n
    | None -> let n = Cache.length !numbers in Cache.add !numbers w n; n

  (* in place, and ints are compared as such: with List.sort_uniq it was a quarter of an answer *)
  let rec sort (a : t) lo hi =
    if hi - lo < 16 then
      for i = lo + 1 to hi do
        let x = Array.unsafe_get a i and j = ref (i - 1) in
        while !j >= lo && Array.unsafe_get a !j > x do Array.unsafe_set a (!j + 1) (Array.unsafe_get a !j); decr j done;
        Array.unsafe_set a (!j + 1) x
      done
    else begin
      let x = a.(lo) and y = a.((lo + hi) / 2) and z = a.(hi) in
      let middle = max (min x y) (min (max x y) z) and i = ref lo and j = ref hi in
      while !i <= !j do
        while a.(!i) < middle do incr i done;
        while a.(!j) > middle do decr j done;
        if !i <= !j then begin
          let x = a.(!i) in
          a.(!i) <- a.(!j); a.(!j) <- x; incr i; decr j
        end
      done;
      sort a lo !j;
      sort a !i hi
    end

  (* all numbers once and in order; [a] is not to be used again *)
  let of_numbers (a : t) : t =
    let n = Array.length a in
    sort a 0 (n - 1);
    let kept = ref 0 in
    for i = 0 to n - 1 do
      if i = 0 || a.(i) <> a.(!kept - 1) then begin a.(!kept) <- a.(i); incr kept end
    done;
    Array.sub a 0 !kept

  let%prop "all numbers once and in order" = fun (l : int list) -> of_numbers (Array.of_list l) = Array.of_list (List.sort_uniq Int.compare l)
  let%test "few numbers, many times" =
    let l = List.init 5000 (fun i -> i * 7919 mod 13) in
    of_numbers (Array.of_list l) = Array.init 13 Fun.id

  let of_list ws : t = of_numbers (Array.of_list (List.map number ws))

  let holds (b : t) (n : int) =
    let rec go lo hi =
      lo < hi
      &&
      let mid = (lo + hi) lsr 1 in
      let x = Array.unsafe_get b mid in
      x = n || if n < x then go lo mid else go (mid + 1) hi
    in
    go 0 (Array.length b)

  let mem w b = holds b (number w)

  (* a ranking pass asks for the same terms of thousands of bags: their numbers are looked up once *)
  let asked : (string list * int list) ref = ref ([], [])

  let hits terms b =
    if fst !asked != terms then asked := (terms, List.map number terms);
    List.fold_left (fun acc n -> if holds b n then acc + 1 else acc) 0 (snd !asked)
end

let%test "a bag knows exactly its words" =
  let b = Bag.of_list [ "sign"; "cooki"; "sign"; "session" ] in
  Bag.mem "sign" b && Bag.mem "session" b && Bag.mem "cooki" b && (not (Bag.mem "secret" b)) && Bag.hits [ "sign"; "x"; "session" ] b = 2

(** [bag texts] — the words of several texts as a bag. A text the index brings tokenized is numbered already. *)
let bag texts : Bag.t =
  let numbers text =
    match Cache.find_opt !preloaded text with
    | Some numbers -> Array.init (String.length numbers / 4) (number_at numbers)
    | None -> Array.of_list (List.map Bag.number (words text))
  in
  Bag.of_numbers (Array.concat (List.map numbers texts))

let memo (table : Bag.t Cache.t) id fields : Bag.t =
  match Cache.find_opt table id with
  | Some b -> b
  | None -> let b = bag (fields ()) in Cache.add table id b; b

let uniq xs = List.sort_uniq String.compare xs

(** [has_any ws literals] — does any of [literals] (plain English words, normalized here the way [ws]
    were: stemmed, folded) occur among [ws]. Code that asks "does the task say choose?" compares through
    this, never against a raw literal a stem would never equal. *)
let has_any ws literals = List.exists (fun l -> List.exists (fun w -> mem w ws) (words l)) literals

let query s = uniq (words s)

let contains_word ~word text = List.exists (( = ) word) (words text)

(* The path that an odoc reference names, without the kinds that tell two of one name apart: {!val:signal} is [signal]. *)
let reference target =
  String.split_on_char '.' target
  |> List.map (fun name -> match String.rindex_opt name ':' with Some i -> String.sub name (i + 1) (String.length name - i - 1) | None -> name)
  |> String.concat "."

let%test "a reference with its kind" = List.map reference [ "val:signal"; "module:Browser.val:rect"; "Fur.signal" ] = [ "signal"; "Browser.rect"; "Fur.signal" ]

(* Flatten odoc markup to plain text for one-line summaries: [code] -> code, {!X} -> X,
   {b bold} -> bold, a {1 Heading} marker's "{1 " is dropped (the digit must not leak into prose),
   stray closing braces vanish. A scanner, not a parser — summaries are one line, worst case a
   marker's word is kept as text. *)
let odoc_plain s =
  let n = String.length s in
  let b = Buffer.create n in
  let i = ref 0 in
  while !i < n do
    (match s.[!i] with
     | '{' ->
       let j = ref (!i + 1) in
       (match if !j < n then Some s.[!j] else None with
        | Some '!' -> (* {!Cross.ref} -> keep the path *)
          let stop = ref (!j + 1) in
          while !stop < n && s.[!stop] <> '}' && s.[!stop] <> ' ' do incr stop done;
          Buffer.add_string b (reference (String.sub s (!j + 1) (!stop - !j - 1)));
          j := !stop
        | Some ('0' .. '9') | Some ('a' .. 'z') ->
          (* {1 …} / {1:anchor …} headings, {b …}/{e …}/{i …}/{ul …} styles: drop marker + one space *)
          while !j < n && s.[!j] <> ' ' && s.[!j] <> '}' do incr j done;
          if !j < n && s.[!j] = ' ' then incr j
        | _ -> ());
       i := !j
     | '}' | '[' | ']' -> incr i
     | c ->
       Buffer.add_char b c;
       incr i)
  done;
  String.trim (Buffer.contents b)

let%test "heading marker dropped, digit does not leak" =
  odoc_plain "{1 Route-as-paw primitives}  Build a single route" = "Route-as-paw primitives  Build a single route"

let%test "cross-ref keeps the path, code brackets vanish" =
  odoc_plain "see {!Fur.signal} and [get s]" = "see Fur.signal and get s" && odoc_plain "a {!val:signal}." = "a signal."

let%test "styles unwrap" = odoc_plain "{b bold} and {e emph}" = "bold and emph"
let%test "anchored heading" = odoc_plain "{2:setup Setup} steps" = "Setup steps"
let%test "plain text untouched" = odoc_plain "no markup here." = "no markup here."
