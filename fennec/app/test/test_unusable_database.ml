(* A server whose database cannot be opened says why in a sentence and ends, and while it is developed it says what to remove. The
   server is this program, started again. *)

let () =
  if Sys.getenv_opt "SERVES" <> None then begin
    Fennec_pulse_workflow.Migration.ensure ~file:"this one" "an end" (fun () -> exit 0);
    Fennec.serve []
  end

(* how the server ends with this address, and the lines it says *)
let ends_with ?(mode = "development") address =
  let ours = [ ("SERVES", ""); ("MONGO_URL", address); ("FENNEC_ENV", mode) ] in
  let is_ours set = List.exists (fun (name, _) -> String.starts_with ~prefix:(name ^ "=") set) ours in
  let others = List.filter (fun set -> not (is_ours set)) (Array.to_list (Unix.environment ())) in
  let env = Array.of_list (List.map (fun (name, value) -> name ^ "=" ^ value) ours @ others) in
  let ((_, _, err) as server) = Unix.open_process_args_full Sys.executable_name [| Sys.executable_name |] env in
  let said = In_channel.input_all err in
  (Unix.close_process_full server, String.split_on_char '\n' (String.trim said))

let contains part text = match Str.search_forward (Str.regexp_string part) text 0 with _ -> true | exception Not_found -> false

let failed = ref false

let check name ((status, said) as ended) expected =
  let ok = expected ended in
  Printf.printf "  %s %s\n%!" (if ok then "ok  " else "FAIL") name;
  if not ok then begin
    failed := true;
    Printf.printf "    %s\n    %s\n%!" (match status with Unix.WEXITED n -> Printf.sprintf "exit %d" n | _ -> "killed") (String.concat "\n    " said)
  end

(* LMDB has a key and its value side by side *)
let of_another_format file =
  let now = In_channel.with_open_bin file In_channel.input_all in
  let other = Str.global_replace (Str.regexp "format[0-9]") "format0" now in
  if other = now then failwith "no format in the file: how does Burrow note it now?";
  Out_channel.with_open_bin file (fun file -> Out_channel.output_string file other)

let () =
  let dir = Unix.realpath (Filename.temp_dir "fennec-unusable" "") in
  let files = Filename.concat dir "main" in
  let address = "burrow://" ^ files in
  let is_told why = String.starts_with ~prefix:"fennec: " why && contains files why in
  check "a database that is not there yet is made" (ends_with address) (fun ended -> ended = (WEXITED 0, [ "" ]));
  of_another_format (Filename.concat files "data.mdb");
  check "one of another version of Burrow is told, and what to remove" (ends_with address) (function
    | WEXITED 1, [ why; way_out ] -> is_told why && way_out = Printf.sprintf "If nothing in it is needed, remove %s: the app then begins with a new one." files
    | _ -> false);
  check "in production nobody is told to remove a database" (ends_with ~mode:"production" address) (function
    | WEXITED 1, [ why ] -> is_told why
    | _ -> false);
  Array.iter (fun name -> Sys.remove (Filename.concat files name)) (Sys.readdir files);
  Sys.rmdir files;
  check "when it is removed, the app begins with a new one" (ends_with address) (fun ended -> ended = (WEXITED 0, [ "" ]));
  check "an address with a mistake is told" (ends_with "burrow://db/data/main") (function
    | WEXITED 1, [ why ] -> String.starts_with ~prefix:"fennec: MONGO_URL does not work: " why
    | _ -> false);
  check "and a server that does not answer" (ends_with ~mode:"production" "mongodb://127.0.0.1:1/x?serverSelectionTimeoutMS=300") (function
    | WEXITED 1, [ why ] -> String.starts_with ~prefix:"fennec: the database does not answer. " why
    | _ -> false);
  check "and a word for the mode that it does not know" (ends_with ~mode:"staging" address) (fun ended ->
      ended = (WEXITED 1, [ {|fennec: FENNEC_ENV is "staging", and it can be production or development|} ]));
  Array.iter (fun name -> Sys.remove (Filename.concat files name)) (Sys.readdir files);
  Sys.rmdir files;
  Sys.rmdir dir;
  if !failed then exit 1
