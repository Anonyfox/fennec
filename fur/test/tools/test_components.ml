open Fur_tools

let%test "a mirror has each folder with components, and none twice" =
  Folder.having [ ("a.mlx", ""); ("b.mlx", ""); ("forms/deep/c.mlx", ""); ("notes/d.md", "") ] @@ fun folder ->
  Mirror.write ~folder ~path:"web/components" ~into:folder;
  let made = Folder.read folder "dune.inc" in
  List.filter (( <> ) "") (List.tl (String.split_on_char '\n' made))
  = [ "(copy_files# (files %{project_root}/web/components/*.mlx))"; "(copy_files# (files %{project_root}/web/components/forms/deep/*.mlx))" ]

let%test "an island says so at the top of its file" =
  Folder.having
    [ ("oracle.mlx", "type props = { deck : string }\nlet island = Island.v __FILE__ json make\n"); ("sub/blend_builder.mlx", "let island = Fur.Island.plain __FILE__ make");
      ("local.mlx", "let make () =\n  let island = Island.plain __FILE__ inner in\n  <p/>"); ("card.mlx", "(* not Island.v *)\nlet make () = <p/>") ]
  @@ fun folder ->
  Islands.of_components folder = [ "Blend_builder"; "Oracle" ]
  && Islands.boot [ "A"; "B" ] = "let () = Fur_islands.start [ Fur.Island.pack A.island; Fur.Island.pack B.island ]\n"
