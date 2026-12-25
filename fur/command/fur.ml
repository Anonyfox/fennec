let usage =
  {|What a build does with the files of Fur. dune runs it, in the rules of an app:

  fur mlx FILE               the tree of a .mlx, as the preprocessor of its dialect
  fur routes APP INTO        routes.ml and paths.ml, for the pages in the folder APP
  fur styles [--tokens SHEET] MODULE FOLDER…
                             the styles of the components in these folders, as a module
  fur mirror FOLDER PATH INTO
                             a dune.inc that copies the components, for the browser's library
  fur islands FOLDER         the program that wakes the islands of these components|}

let () =
  let run f = match f () with () -> 0 | exception (Failure why | Sys_error why) -> prerr_endline ("fur: " ^ why); 1 in
  let open Fur_tools in
  exit
    (match List.tl (Array.to_list Sys.argv) with
    | [ "mlx"; file ] -> Fur_mlx.preprocess file
    | [ "routes"; app; into ] -> run (fun () -> Routes.write ~app ~into)
    | "styles" :: "--tokens" :: tokens :: into :: (_ :: _ as folders) -> run (fun () -> Styles.write ~tokens ~into folders)
    | "styles" :: into :: (_ :: _ as folders) -> run (fun () -> Styles.write ~into folders)
    | [ "mirror"; folder; path; into ] -> run (fun () -> Mirror.write ~folder ~path ~into)
    | [ "islands"; folder ] -> run (fun () -> print_string (Islands.boot (Islands.of_components folder)))
    | [ "--help" | "-h" | "help" ] -> print_endline usage; 0
    | _ -> prerr_endline usage; 2)
