(* Each first build asks the linker which switches it knows. The answer is one list for dune, and nothing stays behind in
   the folder for temporary files. *)

let starts name prefix = String.length name >= String.length prefix && String.sub name 0 (String.length prefix) = prefix

let check name ok =
  Printf.printf "  %s %s\n%!" (if ok then "ok  " else "FAIL") name;
  if not ok then exit 1

let output command =
  let said = Unix.open_process_args_in command.(0) command in
  let text = String.trim (In_channel.input_all said) in
  check (String.concat " " (Array.to_list command)) (Unix.close_process_in said = Unix.WEXITED 0);
  text

let () =
  let own = Filename.temp_dir "link-flags" "" in
  Unix.putenv "TMPDIR" own;
  (* macOS's mktemp goes to the user's folder whatever TMPDIR says, so look into both *)
  let users = Filename.dirname (output [| "mktemp"; "-u"; "-t"; "fennec.XXXXXX" |]) in
  let probes () =
    let named = List.filter (fun f -> starts f "fennec-ld-probe") (Array.to_list (Sys.readdir users)) in
    List.map (Filename.concat own) (Array.to_list (Sys.readdir own)) @ List.map (Filename.concat users) named
  in
  let before = probes () in
  let flags = output [| "bash"; Sys.argv.(1) |] in
  check "one list for dune" (starts flags "(-" && flags.[String.length flags - 1] = ')' && not (String.contains flags '\n'));
  let left = List.filter (fun f -> not (List.mem f before)) (List.sort_uniq compare (probes ())) in
  List.iter Sys.remove left;
  Sys.rmdir own;
  check ("no file stays behind" ^ String.concat "" (List.map (( ^ ) " ") left)) (left = [])
