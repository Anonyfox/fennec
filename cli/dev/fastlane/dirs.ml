(* See dirs.mli. The ONE place the fastlane reads where "home" and "state" are — every hook config
   (~/.claude, ~/.codex, …), the stable hook binary, and the verdict journal resolve through here.

   [with_home] is the test seam: an install test points the whole fastlane at a temp tree by binding a
   process-local override, instead of [putenv "HOME"] — which mutates the real environment (visible to
   every concurrently running test and every child process) and, if the test dies mid-way, leaves it
   pointed at a deleted dir. The override also stands in for XDG_STATE_HOME, so nothing under test can
   reach the user's real state dir. *)

let override : string option Atomic.t = Atomic.make None

let getenv name = match Sys.getenv_opt name with Some "" | None -> None | Some v -> Some v

let home () =
  match Atomic.get override with Some h -> h | None -> ( match getenv "HOME" with Some h -> h | None -> ".")

let state () =
  match Atomic.get override with
  | Some h -> Filename.concat h ".local/state"
  | None -> ( match getenv "XDG_STATE_HOME" with Some d -> d | None -> Filename.concat (home ()) ".local/state")

let with_home dir f =
  let prev = Atomic.exchange override (Some dir) in
  Fun.protect ~finally:(fun () -> Atomic.set override prev) f

let%test "with_home scopes home AND state, then restores" =
  let real_home = home () and real_state = state () in
  let inside = with_home "/tmp/x" (fun () -> (home (), state ())) in
  inside = ("/tmp/x", "/tmp/x/.local/state") && home () = real_home && state () = real_state

let%test "with_home restores even when the body raises" =
  let real = home () in
  (try with_home "/tmp/y" (fun () -> failwith "boom") with Failure _ -> ());
  home () = real
