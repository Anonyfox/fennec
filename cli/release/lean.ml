(* See lean.mli. *)

(* whole names: the linker of macOS keeps symbols as a tree of their pieces, where the end of count_7 may stand behind any byte, an H too *)
let forbidden = [ "Hunt__"; "Hunt_unit"; "Hunt_prop"; "Yojson" ]

type verdict =
  | Clean
  | Leaked of string list

let needles_in bytes = match List.filter (Util.contains bytes) forbidden with [] -> Clean | leaked -> Leaked leaked

let%test "browser tests leak" = needles_in "....Hunt__Cdp_session...." = Leaked [ "Hunt__" ]
let%test "so do the tests that stand in the code" = needles_in "camlHunt_unit.run was registered" = Leaked [ "Hunt_unit" ]
let%test "the JSON of the tests and the command is not for a server" = needles_in "x Yojson.Safe y" = Leaked [ "Yojson" ]
let%test "a server as it should be" = needles_in "Paw Fennec Fur Bson Eio Pulse Hunt Hunt_869" = Clean
let%test "every leak is reported, in list order" = needles_in "has Yojson and Hunt__Chrome here" = Leaked [ "Hunt__"; "Yojson" ]

let scan ~exe : (verdict, string) result =
  match Util.read_file exe with bytes -> Ok (needles_in bytes) | exception Sys_error msg -> Error msg
