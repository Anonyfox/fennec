(* A file is sent as it lies on the disk, without being read into memory. This one is made when somebody first asks for it. *)
let access = public

let file =
  lazy
    (let path = Filename.temp_file "fennec_download" ".txt" in
     Out_channel.with_open_text path (fun file -> output_string file "hello from send_file");
     at_exit (fun () -> Sys.remove path);
     path)

let get ~conn () = Paw.send_file ~path:(Lazy.force file) conn
