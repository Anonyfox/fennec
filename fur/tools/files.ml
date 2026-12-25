let read file = In_channel.with_open_bin file In_channel.input_all
let write file text = Out_channel.with_open_bin file (fun out -> output_string out text)

(* Every .mlx below a folder, of its place in it, in order. dune makes files there and takes them away again while this looks. *)
let mlx folder =
  let rec below inside =
    match Sys.readdir (Filename.concat folder inside) with
    | exception Sys_error _ -> []
    | entries ->
      Array.sort compare entries;
      List.concat_map
        (fun entry ->
          let file = if inside = "" then entry else inside ^ "/" ^ entry in
          if Filename.check_suffix entry ".mlx" then [ file ]
          else if String.contains entry '.' then [] (* no folder of modules has one in its name *)
          else below file)
        (Array.to_list entries)
  in
  below ""
