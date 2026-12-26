(* See follow.mli. *)

type t = { file : Unix.file_descr; chunk : Bytes.t; begun : Buffer.t (* a line whose end is not there yet *) }

let every = 0.002

let with_file path f =
  let file = Unix.openfile path [ O_RDONLY; O_CLOEXEC ] 0 in
  Fun.protect ~finally:(fun () -> Unix.close file) (fun () -> f { file; chunk = Bytes.create 65536; begun = Buffer.create 256 })

let rec lines t =
  match Unix.read t.file t.chunk 0 (Bytes.length t.chunk) with
  | 0 ->
    if (Unix.fstat t.file).st_size >= Unix.lseek t.file 0 SEEK_CUR then []
    else begin
      ignore (Unix.lseek t.file 0 SEEK_SET);
      Buffer.clear t.begun;
      lines t
    end
  | n -> (
    Buffer.add_subbytes t.begun t.chunk 0 n;
    match List.rev (String.split_on_char '\n' (Buffer.contents t.begun)) with
    | [] | [ _ ] -> lines t
    | rest :: complete ->
      Buffer.clear t.begun;
      Buffer.add_string t.begun rest;
      List.rev complete)

let wait t seconds =
  let until = Unix.gettimeofday () +. seconds in
  let rec look () =
    match lines t with
    | [] when Unix.gettimeofday () < until -> Unix.sleepf every; look ()
    | new_ones -> new_ones
  in
  look ()

let%test_unit "a line is given once, when it is complete, and a file that starts anew is read anew" =
  Hunt_unit.with_files [ ("journal", "one\ntw") ] (fun dir ->
      let path = Filename.concat dir "journal" in
      let write flags text = Out_channel.with_open_gen (Open_wronly :: flags) 0o644 path (fun oc -> output_string oc text) in
      let is what expected got = Hunt_unit.check_eq ~show:(String.concat "|") what ~expected ~got in
      with_file path (fun t ->
          is "what is there" [ "one" ] (lines t);
          is "nothing new" [] (wait t 0.);
          write [ Open_append ] "o\n\nthree\n";
          is "the rest of a line, an empty one and another" [ "two"; ""; "three" ] (wait t 0.);
          write [ Open_trunc ] "new\n";
          is "from the beginning" [ "new" ] (wait t 0.)))

let%test "a line longer than what is read at once" =
  let long = String.make 100_000 'x' in
  Hunt_unit.with_files [ ("journal", long ^ "\nend\n") ] (fun dir ->
      with_file (Filename.concat dir "journal") (fun t -> List.concat (List.init 3 (fun _ -> lines t)) = [ long; "end" ]))
