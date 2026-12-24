(* How many files the process may have open at a time. *)

external limits : unit -> int * int = "paw_open_files"
external allow : int -> unit = "paw_allow_open_files"

let limit () = fst (limits ())

(* Eio's loop fills a table with 8 bytes for each file that may be open when it begins, in every domain. macOS allows 256 unless it is
   asked for more, many a Linux 1024, and in some containers it is a thousand million, for which there is no memory. *)
let enough ~now ~most = min most (max (1 lsl 16) (min (1 lsl 20) now))

let allow_enough () =
  let now, most = limits () in
  let enough = enough ~now ~most in
  if enough <> now then try allow enough with Unix.Unix_error _ -> ()

(* ──── tests ──── *)

let%test "more than there are by themselves" = enough ~now:256 ~most:122_880 = 65_536 && enough ~now:1024 ~most:524_288 = 65_536
let%test "but not more than there can be" = enough ~now:256 ~most:10_240 = 10_240 && enough ~now:1_048_576 ~most:122_880 = 122_880
let%test "what somebody has set stays" = enough ~now:200_000 ~most:500_000 = 200_000
let%test "a table of gigabytes helps nobody" = enough ~now:1_073_741_816 ~most:1_073_741_816 = 1_048_576

let%test_unit "a loop that begins after that has room for more files than the process was allowed before [budget 500ms: opens hundreds of files]" =
  let before = limit () in
  Fun.protect ~finally:(fun () -> allow before) @@ fun () ->
  allow 100;
  allow_enough ();
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let into = Cstruct.create 1 in
  let says _ =
    let ours, theirs = Eio_unix.Net.socketpair_stream ~sw () in
    Eio.Fiber.both (fun () -> Eio.Flow.read_exact ours into) (fun () -> Eio.Fiber.yield (); Eio.Flow.copy_string "x" theirs)
  in
  List.iter says (List.init 200 Fun.id)
