(* a folder with these files, for as long as [f] works with it *)
let having files f =
  let folder = Filename.temp_dir "fur" "tools" in
  let make = ref [ folder ] in
  let rec directory d = if not (Sys.file_exists d) then (directory (Filename.dirname d); Sys.mkdir d 0o755; make := d :: !make) in
  let write (file, text) =
    let file = Filename.concat folder file in
    directory (Filename.dirname file);
    Out_channel.with_open_bin file (fun out -> output_string out text)
  in
  List.iter write files;
  Fun.protect
    ~finally:(fun () -> List.iter (fun d -> Array.iter (fun e -> let e = Filename.concat d e in if not (Sys.is_directory e) then Sys.remove e) (Sys.readdir d); Sys.rmdir d) !make)
    (fun () -> f folder)

let read folder file = In_channel.with_open_bin (Filename.concat folder file) In_channel.input_all

let has text part =
  let n = String.length part in
  let rec go i = i + n <= String.length text && (String.sub text i n = part || go (i + 1)) in
  go 0
