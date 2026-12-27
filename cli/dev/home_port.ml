(* See home_port.mli. *)

let usual = 4000
let file ~root = Filename.concat root ".fennec/port"
let kept ~root = match In_channel.with_open_text (file ~root) In_channel.input_all with text -> int_of_string_opt (String.trim text) | exception Sys_error _ -> None
let of_project ~root = Option.value (kept ~root) ~default:usual

let choose ~is_free ~is_anothers ~root =
  match kept ~root with
  | Some port -> port
  | None when not (is_anothers usual) -> usual (* and if some other program has it, that is named: it goes, and the address stays *)
  | None -> (
    match List.find_opt is_free (List.init 9 (fun i -> usual + (100 * (i + 1)))) with
    | None -> usual
    | Some port ->
      Scaffold.write_file (file ~root) (string_of_int port ^ "\n");
      port)

let%fixture chosen ?(is_free = fun _ -> true) ?(is_anothers = fun _ -> false) root = choose ~is_free ~is_anothers ~root

let%test "a project next to another one has a port of its own, and keeps it" =
  Hunt_unit.with_files [] (fun root ->
      let beside = chosen root ~is_anothers:(( = ) 4000) ~is_free:(fun port -> port > 4100) in
      beside = 4200 && chosen root = 4200 && of_project ~root = 4200)

let%test "for a program that is no project's it does not move" =
  Hunt_unit.with_files [] (fun root -> chosen root ~is_free:(fun _ -> false) = 4000 && of_project ~root = 4000 && not (Sys.file_exists (file ~root)))
