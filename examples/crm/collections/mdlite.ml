(* Notes are markdown-lite — the four things people actually type into a CRM note, and nothing that can
   break the page:

     **bold**   *emphasis*   `code`   - a bullet line   https://links.example

   Paragraphs split on blank lines; a run of "- " lines is a list; a bare http(s) URL becomes a link
   (only http and https — never javascript:). Everything else is text, escaped by the renderer. Pure, so
   the server's first paint and the browser's live timeline format a note identically. *)

type span = Text of string | Bold of string | Em of string | Code of string | Link of string

type block = Para of span list list | Bullets of span list list

let starts_with p s = String.length s >= String.length p && String.sub s 0 (String.length p) = p

(* the inline spans of one line *)
let spans (line : string) : span list =
  let n = String.length line in
  let out = ref [] and text = Buffer.create n in
  let flush () = if Buffer.length text > 0 then (out := Text (Buffer.contents text) :: !out; Buffer.clear text) in
  let close_at i delim = (* the index of the closing [delim] after [i], if any *)
    let d = String.length delim in
    let rec go j = if j + d > n then None else if String.sub line j d = delim then Some j else go (j + 1) in
    go i
  in
  let url_end i = let rec go j = if j < n && line.[j] <> ' ' then go (j + 1) else j in go i in
  let rec walk i =
    if i >= n then ()
    else if line.[i] = '`' then inline i "`" (fun s -> Code s)
    else if i + 1 < n && line.[i] = '*' && line.[i + 1] = '*' then inline i "**" (fun s -> Bold s)
    else if line.[i] = '*' then inline i "*" (fun s -> Em s)
    else if starts_with "https://" (String.sub line i (n - i)) || starts_with "http://" (String.sub line i (n - i)) then begin
      let e = url_end i in
      (* a sentence's last full stop or comma is not part of the link *)
      let e' = if e > i && (line.[e - 1] = '.' || line.[e - 1] = ',' || line.[e - 1] = ')') then e - 1 else e in
      flush ();
      out := Link (String.sub line i (e' - i)) :: !out;
      walk e'
    end
    else (Buffer.add_char text line.[i]; walk (i + 1))
  and inline i delim make =
    let d = String.length delim in
    match close_at (i + d) delim with
    | Some j when j > i + d -> flush (); out := make (String.sub line (i + d) (j - i - d)) :: !out; walk (j + d)
    | _ -> Buffer.add_string text delim; walk (i + d)
  in
  walk 0;
  flush ();
  List.rev !out

let parse (s : string) : block list =
  (* CRLF and a lone CR are line breaks too *)
  let b = Buffer.create (String.length s) in
  String.iteri (fun i c -> if c = '\r' then (if not (i + 1 < String.length s && s.[i + 1] = '\n') then Buffer.add_char b '\n') else Buffer.add_char b c) s;
  let lines = String.split_on_char '\n' (Buffer.contents b) in
  let bullet l = let t = String.trim l in starts_with "- " t || starts_with "* " t in
  let unbullet l = let t = String.trim l in String.trim (String.sub t 2 (String.length t - 2)) in
  let rec go acc = function
    | [] -> List.rev acc
    | l :: rest when String.trim l = "" -> go acc rest
    | l :: _ as ls when bullet l ->
      let items, rest = take bullet ls in
      go (Bullets (List.map (fun l -> spans (unbullet l)) items) :: acc) rest
    | ls ->
      let para, rest = take (fun l -> String.trim l <> "" && not (bullet l)) ls in
      go (Para (List.map (fun l -> spans (String.trim l)) para) :: acc) rest
  and take p = function x :: rest when p x -> let a, b = take p rest in (x :: a, b) | rest -> ([], rest) in
  go [] lines

let%test "bold, emphasis, code and links, and nothing of it is markup" =
  parse "**Iska** wants *winter* oil, `12%` off: https://x.example/c"
  = [ Para [ [ Bold "Iska"; Text " wants "; Em "winter"; Text " oil, "; Code "12%"; Text " off: "; Link "https://x.example/c" ] ] ]
  && parse "<b>hi</b>" = [ Para [ [ Text "<b>hi</b>" ] ] ]

let%test "lines with a dash are a list" = parse "- 40 casks\n- before frost" = [ Bullets [ [ Text "40 casks" ]; [ Text "before frost" ] ] ]
let%test "a star that closes nothing is a star" = parse "2 * 3" = [ Para [ [ Text "2 * 3" ] ] ]

(* the note as plain text, one line — for a mail or a title attribute *)
let plain (s : string) =
  parse s
  |> List.concat_map (function Para ls | Bullets ls -> ls)
  |> List.map (fun spans -> String.concat "" (List.map (function Text t | Bold t | Em t | Code t | Link t -> t) spans))
  |> String.concat " "

let%test "in one line, without any of it" = plain "**Iska** and *oil*\n- casks" = "Iska and oil casks"
