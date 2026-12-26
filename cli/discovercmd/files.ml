(* Files and folders, as the generator of the index reads them: what cannot be read is not there. *)

let read_file path =
  try Some (In_channel.with_open_bin path In_channel.input_all) with _ -> None

(* in the same order everywhere: it decides between two that are as good *)
let entries_of dir =
  let entries = Sys.readdir dir in
  Array.sort String.compare entries;
  entries

let rec collect acc dir suffix =
  match entries_of dir with
  | exception _ -> acc
  | entries ->
    Array.fold_left
      (fun acc name ->
        let path = Filename.concat dir name in
        if name = "_build" || name = "node_modules" || (String.length name > 0 && name.[0] = '.') then acc
        else if (try Sys.is_directory path with _ -> false) then collect acc path suffix
        else if Filename.check_suffix path suffix then path :: acc
        else acc)
      acc entries

let collect_direct dir suffix =
  match entries_of dir with
  | exception _ -> []
  | entries ->
    Array.fold_left
      (fun acc name ->
        let path = Filename.concat dir name in
        if (try Sys.is_directory path with _ -> false) then acc
        else if Filename.check_suffix path suffix then path :: acc
        else acc)
      [] entries
