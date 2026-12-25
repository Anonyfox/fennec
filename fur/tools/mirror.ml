let write ~folder ~path ~into =
  let folders = List.sort_uniq compare (List.map Filename.dirname (Files.mlx folder)) in
  let copy inside = Printf.sprintf "(copy_files# (files %%{project_root}/%s/*.mlx))\n" (if inside = "." then path else path ^ "/" ^ inside) in
  Files.write (Filename.concat into "dune.inc") (Printf.sprintf "; Every .mlx of %s, for the browser.\n" path ^ String.concat "" (List.map copy folders))
