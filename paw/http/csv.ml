(* See csv.mli. One pass over the bytes: a cell is either quoted (["…"], [""] an escaped quote, separators
   and line breaks literal inside) or plain (up to the next separator or line break). Rows remember the
   physical line they start on, so a verdict can say "line 7" even after a cell that spans lines. *)

type error = { line : int; msg : string }
type record = { line : int; cells : (string * string) list }

let bom = "\xEF\xBB\xBF"
let content_type = "text/csv; charset=utf-8"

let strip_bom s =
  if String.length s >= 3 && String.sub s 0 3 = bom then String.sub s 3 (String.length s - 3) else s

(* a spreadsheet formula a cell could smuggle: = @ or a leading tab/CR, or + - that isn't a number (-5 and
   +3.2 are data) *)
let formula v =
  String.length v > 0
  && (match v.[0] with
      | '=' | '@' | '\t' | '\r' -> true
      | '+' | '-' -> Float.of_string_opt v = None
      | _ -> false)

(* guarded: a formula behind any number of guard quotes. [neutralize] adds one quote exactly to these,
   [restore] removes one exactly from these — so the two are inverse on every string *)
let guarded v =
  let n = String.length v in
  let rec quotes i = if i < n && v.[i] = '\'' then quotes (i + 1) else i in
  let k = quotes 0 in
  formula (String.sub v k (n - k))

let restore v = if String.length v > 0 && v.[0] = '\'' && guarded v then String.sub v 1 (String.length v - 1) else v

(* every row with the line it starts on *)
let rows_with_lines ~sep s : ((int * string list) list, error) result =
  let s = strip_bom s in
  let n = String.length s in
  let rows = ref [] and cells = ref [] and cell = Buffer.create 64 in
  let line = ref 1 and row_line = ref 1 and started = ref false in
  let end_cell () = cells := Buffer.contents cell :: !cells; Buffer.clear cell in
  let end_row () =
    end_cell ();
    rows := (!row_line, List.rev !cells) :: !rows;
    cells := [];
    started := false
  in
  (* a line break at [i] (CRLF counts once): the index after it *)
  let after_break i = if s.[i] = '\r' && i + 1 < n && s.[i + 1] = '\n' then i + 2 else i + 1 in
  let rec plain i =
    if i >= n then Ok ()
    else
      match s.[i] with
      | c when c = sep -> started := true; end_cell (); cell_start (i + 1)
      | '\r' | '\n' ->
        end_row ();
        incr line;
        row_line := !line;
        cell_start (after_break i)
      | c -> started := true; Buffer.add_char cell c; plain (i + 1)
  and cell_start i =
    if i < n && s.[i] = '"' then (started := true; quoted ~opened:!line (i + 1)) else plain i
  and quoted ~opened i =
    if i >= n then Error { line = opened; msg = "a quoted cell never closes" }
    else
      match s.[i] with
      | '"' when i + 1 < n && s.[i + 1] = '"' -> Buffer.add_char cell '"'; quoted ~opened (i + 2)
      | '"' -> plain (i + 1) (* the closing quote; anything after it up to the separator is kept *)
      | ('\r' | '\n') as c ->
        let next = after_break i in
        Buffer.add_string cell (if c = '\r' && next = i + 2 then "\r\n" else String.make 1 c);
        incr line;
        quoted ~opened next
      | c -> Buffer.add_char cell c; quoted ~opened (i + 1)
  in
  match cell_start 0 with
  | Error e -> Error e
  | Ok () ->
    (* a final row without a line break; a document ending in a line break has no extra empty row *)
    if !started || Buffer.length cell > 0 || !cells <> [] then end_row ();
    Ok (List.rev !rows)

let restoring neutralized rows = if neutralized then List.map (fun (l, cells) -> (l, List.map restore cells)) rows else rows

let parse ?(sep = ',') ?(neutralized = false) s = Result.map (fun rows -> List.map snd (restoring neutralized rows)) (rows_with_lines ~sep s)

let records ?(sep = ',') ?(neutralized = false) s =
  match Result.map (restoring neutralized) (rows_with_lines ~sep s) with
  | Error e -> Error e
  | Ok [] -> Error { line = 1; msg = "no header row" }
  | Ok ((_, header) :: rows) ->
    let header = List.map String.trim header in
    let width = List.length header in
    Ok
      (List.map
         (fun (line, cells) ->
           let cells = List.filteri (fun i _ -> i < width) cells in
           let padded = cells @ List.init (width - List.length cells) (fun _ -> "") in
           ({ line; cells = List.combine header padded } : record))
         rows)

let get (r : record) column = match List.assoc_opt column r.cells with Some v -> v | None -> ""
let is_blank (r : record) = List.for_all (fun (_, v) -> String.trim v = "") r.cells

let needs_quotes ~sep v =
  String.exists (fun c -> c = sep || c = '"' || c = '\r' || c = '\n') v
  || (String.length v > 0 && (v.[0] = ' ' || v.[String.length v - 1] = ' '))

let cell ~sep ~neutralize v =
  let v = if neutralize && guarded v then "'" ^ v else v in
  if needs_quotes ~sep v then
    let b = Buffer.create (String.length v + 2) in
    Buffer.add_char b '"';
    String.iter (fun c -> if c = '"' then Buffer.add_string b "\"\"" else Buffer.add_char b c) v;
    Buffer.add_char b '"';
    Buffer.contents b
  else v

let to_string ?(sep = ',') ?(bom = false) ?(neutralize = false) rows =
  let b = Buffer.create 1024 in
  if bom then Buffer.add_string b "\xEF\xBB\xBF";
  List.iter
    (fun row ->
      Buffer.add_string b (String.concat (String.make 1 sep) (List.map (cell ~sep ~neutralize) row));
      Buffer.add_string b "\r\n")
    rows;
  Buffer.contents b

(* ── tests ─────────────────────────────────────────────────────────────────────────────────────── *)

let%test "plain cells, LF and CRLF line ends, no trailing empty row" =
  parse "a,b\n1,2\n" = Ok [ [ "a"; "b" ]; [ "1"; "2" ] ]
  && parse "a,b\r\n1,2\r\n" = Ok [ [ "a"; "b" ]; [ "1"; "2" ] ]
  && parse "a,b\r1,2" = Ok [ [ "a"; "b" ]; [ "1"; "2" ] ]
  && parse "a,b\n1,2" = Ok [ [ "a"; "b" ]; [ "1"; "2" ] ]
  && parse "" = Ok []

let%test "quoted cells: separators, doubled quotes and line breaks inside" =
  parse "name,note\n\"Den, Ridge\",\"said \"\"hi\"\"\"\n\"two\nlines\",x\n"
  = Ok [ [ "name"; "note" ]; [ "Den, Ridge"; "said \"hi\"" ]; [ "two\nlines"; "x" ] ]

let%test "empty cells and blank lines are kept where they are" =
  parse "a,,c\n\n,\n" = Ok [ [ "a"; ""; "c" ]; [ "" ]; [ ""; "" ] ]

let%test "Excel's byte-order mark is not part of the first header" =
  parse "\xEF\xBB\xBFname,region\nx,y\n" = Ok [ [ "name"; "region" ]; [ "x"; "y" ] ]

let%test "another separator: semicolons, tabs" =
  parse ~sep:';' "a;b\n1,5;2\n" = Ok [ [ "a"; "b" ]; [ "1,5"; "2" ] ] && parse ~sep:'\t' "a\tb\n" = Ok [ [ "a"; "b" ] ]

let%test "a quote that never closes is an error naming the line it opened on" =
  parse "a,b\n1,\"open\nstill\n" = Error { line = 2; msg = "a quoted cell never closes" }

let%test "records: by header name, line numbers survive multi-line cells, ragged rows pad and trim" =
  match records "name , email\n\"Ridge\nden\",r@x.io\nSandpit\nA,b,extra\n\n" with
  | Ok [ r1; r2; r3; r4 ] ->
    r1.line = 2 && get r1 "name" = "Ridge\nden" && get r1 "email" = "r@x.io"
    && r2.line = 4 && get r2 "name" = "Sandpit" && get r2 "email" = ""
    && r3.line = 5 && r3.cells = [ ("name", "A"); ("email", "b") ]
    && r4.line = 6 && is_blank r4 && not (is_blank r1)
    && get r1 "nope" = ""
  | _ -> false

let%test "records of an empty document: no header row" = records "" = Error { line = 1; msg = "no header row" }

let%test "writing quotes only what needs it, CRLF lines, optional BOM" =
  to_string [ [ "name"; "note" ]; [ "Den, Ridge"; "said \"hi\"" ]; [ "two\nlines"; " pad" ]; [ "plain"; "" ] ]
  = "name,note\r\n\"Den, Ridge\",\"said \"\"hi\"\"\"\r\n\"two\nlines\",\" pad\"\r\nplain,\r\n"
  && to_string ~bom:true [ [ "x" ] ] = "\xEF\xBB\xBFx\r\n"

let%test "neutralize defuses formulas but leaves numbers alone" =
  to_string ~neutralize:true [ [ "=HYPERLINK(\"x\")"; "+49 30 1234"; "-5"; "+3.5"; "@sum"; "-cmd|x"; "ok" ] ]
  = "\"'=HYPERLINK(\"\"x\"\")\",'+49 30 1234,-5,+3.5,'@sum,'-cmd|x,ok\r\n"

let%test "a guard is unambiguous: restore undoes neutralize, even on cells that look guarded already" =
  List.for_all
    (fun v -> restore (match parse ~neutralized:false (to_string ~neutralize:true [ [ v ] ]) with Ok [ [ c ] ] -> c | _ -> "?") = v)
    [ "=x"; "'=x"; "''=x"; "'tis"; "-5"; "+cmd"; "plain"; "'"; "" ]
  && parse ~neutralized:true (to_string ~neutralize:true [ [ "=1+1"; "'=2"; "ok" ] ]) = Ok [ [ "=1+1"; "'=2"; "ok" ] ]

let%prop "neutralize then restore is the identity on any cell" = fun (v : string) ->
  let g = if guarded v then "'" ^ v else v in
  restore g = v

let%prop "what to_string writes, parse reads back exactly" =
  let open Fennec_hunt_prop in
  let cell = Gen.(string_size ~gen:(oneof_list [ 'a'; 'Z'; ','; '"'; '\n'; '\r'; ' '; ';'; '1' ]) (int_range 0 6)) in
  forall
    ~print:Print.(list (list string))
    Gen.(list_size (int_range 1 6) (list_size (int_range 1 5) cell))
    (fun rows -> parse (to_string rows) = Ok rows)
