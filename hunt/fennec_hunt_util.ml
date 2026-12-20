(* hunt's own use of the text helpers every caliber exposes (Fennec_hunt_text, in fennec-hunt.unit —
   which can't carry inline tests itself, the ppx depends on it): one implementation, tested here. *)
include Fennec_hunt_text

(* a suite file whose tests never registered: its module was not linked into the runner *)
let unlinked file =
  Printf.sprintf
    "%s registered no tests — it isn't linked into the runner. A cut's dune keeps its suites in a library with \
     (library_flags (-linkall)) beside the one-line run executable (`fennec test new <cut> <name>` writes it)."
    file

(* ──── contains ──── *)
let%test "contains: empty needle"      = contains "anything" ""
let%test "contains: empty haystack"    = not (contains "" "x")
let%test "contains: exact match"       = contains "hello" "hello"
let%test "contains: substring"         = contains "hello world" "lo wo"
let%test "contains: no match"          = not (contains "hello" "xyz")
let%test "contains: at end"            = contains "foobar" "bar"
let%test "contains: needle longer"     = not (contains "ab" "abc")
let%test "contains: both empty"        = contains "" ""

(* ──── count_of / index_of / all_after / url_encode ──── *)
let%test "count_of: non-overlapping" = count_of "aaaa" "aa" = 2
let%test "count_of: none, empty needle" = count_of "abc" "x" = 0 && count_of "abc" "" = 0
let%test "index_of: from" = index_of "a.b.c" "." = Some 1 && index_of ~from:2 "a.b.c" "." = Some 3
let%test "index_of: past the end" = index_of ~from:9 "abc" "c" = None
let%test "all_after: every value, in order" =
  all_after {|<a href="/x">x</a><a href="/y">y</a>|} {|href="|} = [ "/x"; "/y" ]
let%test "all_after: an unterminated value is dropped" = all_after {|id="a" id="b|} {|id="|} = [ "a" ]
let%test "url_encode: a path as one value" = url_encode "/dens/7 a" = "%2Fdens%2F7%20a"
