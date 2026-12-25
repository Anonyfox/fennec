(* What only a browser has. On a server these do nothing, or give None. *)

module Platform = Fur_platform

let focus = Platform.focus
let scroll_to = Platform.scroll_to
let local_get = Platform.local_get
let local_set = Platform.local_set
let local_remove = Platform.local_remove
type rect = { left : float; top : float; width : float; height : float }
let rect sel = Option.map (fun (left, top, width, height) -> { left; top; width; height }) (Platform.rect sel)
let viewport = Platform.viewport
let copy = Platform.clipboard_write
let save_image = Platform.save_image
