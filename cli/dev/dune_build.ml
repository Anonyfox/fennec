(* See dune_build.mli. *)

type ended = { is_good : bool; said : string }
type t = { held : Lifeline.t; mutable fd : Unix.file_descr option; heard : Buffer.t; mutable result : ended option }

let distrust ~root =
  let mark = Build_dir.watching ~root in
  Sys.file_exists mark
  && begin
    List.iter (fun file -> try Sys.remove file with Sys_error _ -> ()) [ Build_dir.dune_record ~root; mark ];
    true
  end

let start_program ~mark program =
  let ours, theirs = Unix.pipe ~cloexec:true () in
  let nothing = Unix.openfile "/dev/null" [ Unix.O_WRONLY; Unix.O_CLOEXEC ] 0 in
  let held = Lifeline.start ~mark ~stdout:nothing ~stderr:theirs program in
  List.iter Unix.close [ theirs; nothing ];
  { held; fd = Some ours; heard = Buffer.create 1024; result = None }

let start ~root ~is_quiet targets =
  let nice = if is_quiet then [ "nice"; "-n"; "10" ] else [] in
  start_program ~mark:(Build_dir.watching ~root) (nice @ [ "dune"; "build" ] @ Build_dir.profile_flag () @ targets)

let waiting t = t.fd
let pid t = Lifeline.pid t.held
let stop t = if t.result = None then try Unix.kill (pid t) Sys.sigterm with Unix.Unix_error _ -> ()

let rec listen t =
  let piece = Bytes.create 8192 in
  match t.fd with
  | Some fd when (match Unix.select [ fd ] [] [] 0. with [], _, _ -> false | _ -> true | exception Unix.Unix_error _ -> false) -> (
    match Unix.read fd piece 0 (Bytes.length piece) with
    | 0 -> Unix.close fd; t.fd <- None
    | n -> Buffer.add_subbytes t.heard piece 0 n; listen t
    | exception Unix.Unix_error (EINTR, _, _) -> listen t)
  | _ -> ()

let ended t =
  if t.result = None then begin
    listen t;
    (* what it says last is read before its end is believed *)
    if t.fd = None then
      match Unix.waitpid [ Unix.WNOHANG ] (pid t) with
      | 0, _ | (exception Unix.Unix_error (EINTR, _, _)) -> ()
      | _, status ->
        Lifeline.close t.held;
        t.result <- Some { is_good = status = WEXITED 0; said = Diagnostics.strip_ansi (Buffer.contents t.heard) }
      | exception Unix.Unix_error _ -> t.result <- Some { is_good = false; said = Buffer.contents t.heard }
  end;
  t.result

let is_locked_out ended = (not ended.is_good) && Diagnostics.find_sub ended.said "has locked the build directory" <> None

let%test "another dune is there: that says nothing of the files" =
  let said = "Error: A running dune (pid: 4711) instance has locked the build directory.\nIf this is not the case, please delete \"_build/.lock\".\n" in
  is_locked_out { is_good = false; said } && (not (is_locked_out { is_good = false; said = "Error: Unbound value a\n" })) && not (is_locked_out { is_good = true; said })
