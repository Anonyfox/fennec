type t = { entries : string -> string list; is_folder : string -> bool; read : string -> string option; says : string -> Says.page; names : string -> string list }

let on_disk root =
  let at path = if path = "" then root else Filename.concat root path in
  let entries folder =
    match Sys.readdir (at folder) with
    | exception Sys_error _ -> []
    | entries ->
      Array.sort compare entries;
      Array.to_list entries
  in
  let read file = match In_channel.with_open_bin (at file) In_channel.input_all with text -> Some text | exception Sys_error _ -> None in
  { entries;
    is_folder = (fun path -> match Sys.is_directory (at path) with is -> is | exception Sys_error _ -> false);
    read;
    says = (fun file -> Says.page (Option.value (read file) ~default:""));
    names = (fun file -> Says.names (Option.value (read file) ~default:"")) }

let is_there t path = List.mem (Filename.basename path) (t.entries (match Filename.dirname path with "." -> "" | folder -> folder))
let text t file = Option.value (t.read file) ~default:""

let rec files t folder =
  let one entry =
    let path = if folder = "" then entry else folder ^ "/" ^ entry in
    if String.contains entry '.' then [ path ] else if t.is_folder path then files t path else []
  in
  List.concat_map one (t.entries folder)
