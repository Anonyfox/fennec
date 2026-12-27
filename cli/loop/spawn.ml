type t = { pid : int; ear : Unix.file_descr }

let nothing = lazy (Unix.openfile "/dev/null" [ O_RDWR; O_CLOEXEC ] 0)

let environment = function
  | [] -> Unix.environment ()
  | settings ->
    let is_set entry = List.exists (fun (name, _) -> String.starts_with ~prefix:(name ^ "=") entry) settings in
    Array.of_list (List.map (fun (name, value) -> name ^ "=" ^ value) settings @ List.filter (fun entry -> not (is_set entry)) (Array.to_list (Unix.environment ())))

let start ~folder ~settings ?input ?output words =
  let out = match output with Some file -> Unix.openfile file [ O_WRONLY; O_CREAT; O_TRUNC; O_CLOEXEC ] 0o644 | None -> Lazy.force nothing in
  let ear, mouth = Unix.pipe ~cloexec:true () in
  (* a program starts where its parent is, and this parent does nothing else meanwhile *)
  let here = Unix.getcwd () in
  let pid =
    Fun.protect
      ~finally:(fun () -> Unix.chdir here; Unix.close mouth; if output <> None then Unix.close out)
      (fun () -> Unix.chdir folder; Unix.create_process_env (List.hd words) (Array.of_list words) (environment settings) (match input with Some input -> input | None -> Lazy.force nothing) out mouth)
  in
  { pid; ear }

let rec reap t = match Unix.waitpid [] t.pid with _, status -> status | exception Unix.Unix_error (EINTR, _, _) -> reap t

let kill t =
  (try Unix.kill t.pid Sys.sigkill with Unix.Unix_error _ -> ());
  Unix.close t.ear;
  ignore (reap t)
