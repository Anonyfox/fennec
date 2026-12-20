(** CSV (RFC 4180) — read what spreadsheets write, write what spreadsheets read. Pure.

    {[
      (* an upload: one record per data row, cells by header name, line numbers for verdicts *)
      match Csv.records body with
      | Error e -> Printf.sprintf "line %d: %s" e.line e.msg
      | Ok rows ->
        List.iter (fun (r : Csv.record) -> ignore (Csv.get r "email", r.line)) rows; "ok"

      (* an export: a header and rows → bytes a spreadsheet opens, served as a download *)
      Paw.download ~content_type:Csv.content_type ~filename:"dens.csv"
        (Csv.to_string ~bom:true [ [ "name"; "region" ]; [ "Ridge den"; "north" ] ]) conn
    ]}

    Reading accepts the real world: quoted cells with [""] escapes, separators and line breaks
    inside quotes, CRLF / LF / CR line ends, a UTF-8 byte-order mark (Excel's), a missing final line
    break. Writing quotes only what needs it and ends lines with CRLF, as RFC 4180 says. *)

(** A malformed document: the 1-based [line] where the problem starts and what it is. *)
type error = { line : int; msg : string }

(** [parse s] — every row of [s] as its cells, in order. [?sep] (default [',']) is the separator
    ([';'] for many European spreadsheets, ['\t'] for TSV). An empty document is [[]]; a blank line
    is the row [[""]]. The only error is a quote that never closes. [~neutralized:true] reads a file
    written with [to_string ~neutralize:true] back exactly: each cell goes through {!restore}. *)
val parse : ?sep:char -> ?neutralized:bool -> string -> (string list list, error) result

(** A data row read against the header row: its 1-based [line] in the document (for a verdict that
    names it) and its cells by column name, in header order. *)
type record = { line : int; cells : (string * string) list }

(** [records s] — the first row is the header (names trimmed); every following row becomes a
    {!record}. A short row reads its missing cells as [""]; cells past the header are dropped. Blank
    lines are KEPT (every cell [""]) so an importer can report them — skip them with {!is_blank}.
    [Error] for a quote that never closes, or a document without a header row. [~neutralized] as for
    {!parse}. *)
val records : ?sep:char -> ?neutralized:bool -> string -> (record list, error) result

(** [get r column] — the cell under [column] ([""] if the header has no such column). *)
val get : record -> string -> string

(** Every cell of the record is empty (or whitespace) — a blank line in the spreadsheet. *)
val is_blank : record -> bool

(** [to_string rows] — the rows as CSV: cells quoted when they hold the separator, a quote, a line
    break or surrounding spaces (quotes doubled), lines ended by CRLF. [~bom:true] prefixes the UTF-8
    byte-order mark so Excel reads accents right. [~neutralize:true] defuses spreadsheet formulas in
    text you didn't write — for exporting user-entered data opened in a spreadsheet: a cell starting
    with [=], [@], a tab or a CR, or with [+] / [-] that isn't a number, gets a guard ['] in front
    ([-5] and [+3.5] are numbers and stay as they are). The guard is unambiguous — a cell that already
    reads like a guarded formula (['=x]) is guarded again — so {!restore} undoes it exactly. *)
val to_string : ?sep:char -> ?bom:bool -> ?neutralize:bool -> string list list -> string

(** [restore cell] — take [~neutralize]'s guard back off one cell: ["'=SUM(A1)"] → ["=SUM(A1)"],
    ["''=x"] → ["'=x"]; a cell without a guard is returned as it is. [restore] after [neutralize] is
    the identity on every string. *)
val restore : string -> string

(** ["text/csv; charset=utf-8"] — the content type to serve a CSV under. *)
val content_type : string
