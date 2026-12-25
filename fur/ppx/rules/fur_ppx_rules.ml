module Tree = Tree
module Style = Style
module For_the_server = For_the_server

let is_component str = Filename.check_suffix (Tree.file str) ".mlx"
let lower ~scope ~signals str = Jsx.lower ~scope ~signals (Component.templates str)

let component ?for_the_browser str =
  let scope, str = Style.take str in
  let str =
    match for_the_browser with
    | None -> str
    | Some parts -> For_the_server.(leave_out ~parts ~always:[ "view"; "make" ] ~others:`Stays (shell str))
  in
  let signals = is_component str in
  let lowered = Component.with_params (lower ~scope ~signals str) in
  if signals then Component.shape lowered else lowered
