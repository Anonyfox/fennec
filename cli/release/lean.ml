(* See lean.mli. *)

let forbidden = [ "Hunt_"; "Yojson" ]

type verdict =
  | Clean
  | Leaked of string list

(* cuts no substring at each place: a server is tens of megabytes *)
let contains bytes needle =
  let n = String.length needle in
  let rec same i j = j = n || (String.unsafe_get bytes (i + j) = String.unsafe_get needle j && same i (j + 1)) in
  let last = String.length bytes - n in
  let rec from i = i <= last && match String.index_from_opt bytes i needle.[0] with Some i -> i <= last && (same i 1 || from (i + 1)) | None -> false in
  from 0

let needles_in bytes = match List.filter (contains bytes) forbidden with [] -> Clean | leaked -> Leaked leaked

let%test "browser tests leak" = needles_in "....Hunt__Cdp_session...." = Leaked [ "Hunt_" ]
let%test "so do the tests that stand in the code" = needles_in "camlHunt_unit.run was registered" = Leaked [ "Hunt_" ]
let%test "the JSON of the tests and the command is not for a server" = needles_in "x Yojson.Safe y" = Leaked [ "Yojson" ]
let%test "a server as it should be" = needles_in "Paw Fennec Fur Bson Eio Pulse Hunt" = Clean
let%test "every leak is reported, in list order" = needles_in "has Yojson and Hunt__Chrome here" = Leaked [ "Hunt_"; "Yojson" ]

let scan ~exe : (verdict, string) result =
  match Util.read_file exe with bytes -> Ok (needles_in bytes) | exception Sys_error msg -> Error msg
