(* See dune_watch.mli for the grammar and the design rationale. *)

type outcome = Ok | Errors of int
type line = Trigger of string | Settled of outcome | Other

(* ---- the pure, total line classifier (the only dune-format knowledge) ---- *)

let find_sub (hay : string) (needle : string) : int option =
  let lh = String.length hay and ln = String.length needle in
  if ln = 0 then Some 0
  else
    let rec go i = if i + ln > lh then None else if String.sub hay i ln = needle then Some i else go (i + 1) in
    go 0

let contains hay needle = find_sub hay needle <> None

(* the first run of digits at or after [from] *)
let int_from (s : string) (from : int) : int option =
  let n = String.length s in
  let i = ref from in
  while !i < n && not (s.[!i] >= '0' && s.[!i] <= '9') do incr i done;
  let j = ref !i in
  while !j < n && s.[!j] >= '0' && s.[!j] <= '9' do incr j done;
  if !j > !i then int_of_string_opt (String.sub s !i (!j - !i)) else None

(* the text between the first '(' and the matching last ')' *)
let parenthetical (s : string) : string =
  match (String.index_opt s '(', String.rindex_opt s ')') with
  | Some i, Some j when j > i + 1 -> String.sub s (i + 1) (j - i - 1)
  | _ -> ""

(* strip ANSI CSI escapes (e.g. colour). dune's piped stderr is normally plain, but
   CLICOLOR_FORCE / some CI wrappers force colour even on a pipe — and a leading "\027[31m"
   carries digits ("31") that would otherwise corrupt the error-count scan below. *)
let strip_ansi (s : string) : string =
  if not (String.contains s '\027') then s
  else begin
    let b = Buffer.create (String.length s) and n = String.length s and i = ref 0 in
    while !i < n do
      if s.[!i] = '\027' && !i + 1 < n && s.[!i + 1] = '[' then begin
        i := !i + 2;
        while !i < n && not (s.[!i] >= '@' && s.[!i] <= '~') do incr i done; (* CSI params … *)
        if !i < n then incr i (* … then the final byte *)
      end
      else (Buffer.add_char b s.[!i]; incr i)
    done;
    Buffer.contents b
  end

let classify_line (raw : string) : line =
  let line = strip_ansi raw in
  if contains line "waiting for filesystem changes" then
    (* "Success, waiting…" vs "Had <n> error(s), waiting…". Anchor the count AFTER the "Had "
       token so a stray digit elsewhere (a path, a timestamp) can't be read as the error count. *)
    if contains line "error" then
      let n = match find_sub line "Had " with Some i -> int_from line (i + 4) | None -> int_from line 0 in
      Settled (Errors (match n with Some n -> n | None -> 1))
    else Settled Ok
  else if contains line "NEW BUILD" && String.contains line '(' then Trigger (parenthetical line)
  else Other

(* as dune 3.23 writes it: should another dune say it in other words, this fails, and not the dev server silently *)
let%test_unit "what a line of dune's watch mode says" =
  let is line says = Hunt_unit.check line (classify_line line = says) in
  is "Success, waiting for filesystem changes..." (Settled Ok);
  is "Had 1 error, waiting for filesystem changes..." (Settled (Errors 1));
  is "Had 12 errors, waiting for filesystem changes..." (Settled (Errors 12));
  is "********** NEW BUILD (main.ml changed) **********" (Trigger "main.ml changed");
  is "********** NEW BUILD (helper.ml changed, and 1 more change) **********" (Trigger "helper.ml changed, and 1 more change");
  is {|File "main.ml", line 1, characters 19-31:|} Other;
  is "Error: Syntax error: operator expected." Other;
  is "1 | let () = print_int \"x\"" Other;
  is "" Other;
  is "  Success, waiting for filesystem changes... " (Settled Ok);
  is "\027[1;31mHad 3 errors, waiting for filesystem changes...\027[0m" (Settled (Errors 3));
  is "12:34 Had 3 errors, waiting for filesystem changes..." (Settled (Errors 3))

(* ---- the IO layer: spawn dune, read its stderr, assemble events ---- *)

type event =
  | Build_started (* the watcher began a rebuild (dune's "NEW BUILD") — emitted once per cycle, before the settle *)
  | Settled_build of { outcome : outcome; triggers : string list; messages : string; duration_ms : float option }
  | Exited

type t = {
  mutable held : Lifeline.t option; (* none over a plain pipe, and none that was stopped *)
  fd : Unix.file_descr; (* read end of dune's stderr *)
  carry : Buffer.t; (* partial trailing line between reads *)
  mutable triggers : string list; (* reversed, since the last settle *)
  msg : Buffer.t; (* accumulated diagnostics since the last settle *)
  mutable started : float option; (* wall-clock of the first trigger in this cycle *)
  mutable building : bool; (* a build has started ("NEW BUILD") and not yet settled *)
  mutable since : float option; (* as [started], and set from the spawn on: dune announces no first build *)
  queue : event Queue.t; (* parsed-but-not-yet-polled events *)
  mutable eof : bool;
}

let pid t = Option.fold ~none:0 ~some:Lifeline.pid t.held
let fd t = t.fd
let is_building t = t.building
let since t = t.since
let last_words t = List.filter (( <> ) "") (String.split_on_char '\n' (Buffer.contents t.msg))

let now () = Unix.gettimeofday ()

let reading ~held fd =
  { held; fd; carry = Buffer.create 1024; triggers = []; msg = Buffer.create 1024; started = None; building = false;
    since = Some (now ()); queue = Queue.create (); eof = false }

let distrust () =
  let root = Sys.getcwd () in
  let mark = Build_dir.watching ~root in
  Sys.file_exists mark
  && begin
    List.iter (fun file -> try Sys.remove file with Sys_error _ -> ()) [ Build_dir.dune_record ~root; mark ];
    true
  end

let start (targets : string list) : t =
  ignore (distrust ());
  let rd, wr = Unix.pipe ~cloexec:false () in
  (* the dev loop builds under a custom `fastdev` profile = dev minus `-g`: the bytecode link skips
     writing the whole-image debug section (the dominant ~180ms on every server relink), so an edit
     rebuilds in a fraction of the time. The catch used to be that `fastdev` and `dev` shared one
     `_build/default`, so each invalidated the other — switching between `fennec dev` and `dune build`/
     `fennec test` forced a full rebuild. That is now solved by a per-profile BUILD DIR (see
     {!build_dir} / the [--build-dir] below): like cargo's debug/ vs release/, each profile keeps its
     own cache, so both stay warm. Override the profile with FENNEC_DEV_PROFILE. *)
  let profile = Build_dir.profile () in
  let args = "dune" :: "build" :: "--watch" :: "--profile" :: profile :: targets in
  (* dune's status + diagnostics go to STDERR — capture those; its stdout is only progress/asset-
     copy chatter, which the supervisor's own UI replaces, so send it to /dev/null. *)
  let devnull = try Unix.openfile "/dev/null" [ Unix.O_WRONLY ] 0 with _ -> Unix.stdout in
  let held = Lifeline.start ~mark:(Build_dir.watching ~root:(Sys.getcwd ())) ~stdout:devnull ~stderr:wr args in
  Unix.close wr;
  if devnull <> Unix.stdout then (try Unix.close devnull with _ -> ());
  reading ~held:(Some held) rd

(* feed one complete (newline-stripped) line into the assembler *)
let feed_line t (raw : string) =
  let line = if String.length raw > 0 && raw.[String.length raw - 1] = '\r' then String.sub raw 0 (String.length raw - 1) else raw in
  match classify_line line with
  | Trigger desc ->
    (* the FIRST trigger of a cycle starts the clock AND emits a Build_started, so a consumer learns a
       rebuild is underway before it settles (the agent hook gates its wait on this). *)
    if t.started = None then (t.started <- Some (now ()); Queue.push Build_started t.queue);
    if t.since = None then t.since <- t.started;
    t.building <- true;
    t.triggers <- desc :: t.triggers
  | Settled outcome ->
    t.building <- false;
    t.since <- None;
    let duration_ms = match t.started with Some s -> Some ((now () -. s) *. 1000.) | None -> None in
    Queue.push
      (Settled_build { outcome; triggers = List.rev t.triggers; messages = Buffer.contents t.msg; duration_ms })
      t.queue;
    t.triggers <- [];
    Buffer.clear t.msg;
    t.started <- None
  | Other ->
    (* keep real diagnostics, drop blank lines and the asterisk banner remnants. Cap the buffer
       so a pathological non-settling error stream can't grow it without bound. *)
    let trimmed = String.trim line in
    if trimmed <> "" && (not (contains trimmed "**********")) && Buffer.length t.msg < 65536 then (
      Buffer.add_string t.msg line;
      Buffer.add_char t.msg '\n')

(* drain complete lines out of [carry] *)
let drain_lines t =
  let s = Buffer.contents t.carry in
  Buffer.clear t.carry;
  let n = String.length s in
  let start = ref 0 in
  for i = 0 to n - 1 do
    if s.[i] = '\n' then (
      feed_line t (String.sub s !start (i - !start));
      start := i + 1)
  done;
  if !start < n then Buffer.add_string t.carry (String.sub s !start (n - !start))

(* build a watcher over an arbitrary fd WITHOUT spawning dune — test seam only (see .mli) *)
let of_fd = reading ~held:None

let read_once t =
  let buf = Bytes.create 8192 in
  match Unix.read t.fd buf 0 (Bytes.length buf) with
  | 0 ->
    (* dune closed the pipe. If its final write was a complete line WITHOUT a trailing newline
       (a process dying mid-flush), it's sitting in [carry] — flush it so that last settle isn't
       silently lost and reported as a bare [Exited]. *)
    if Buffer.length t.carry > 0 then (feed_line t (Buffer.contents t.carry); Buffer.clear t.carry);
    t.eof <- true
  | k ->
    Buffer.add_subbytes t.carry buf 0 k;
    drain_lines t
  | exception _ -> t.eof <- true

let is_readable t timeout = match Unix.select [ t.fd ] [] [] timeout with [], _, _ | (exception Unix.Unix_error _) -> false | _ -> true

let poll t ~timeout : event option =
  if Queue.is_empty t.queue && (not t.eof) && is_readable t timeout then read_once t;
  if not (Queue.is_empty t.queue) then Some (Queue.pop t.queue) else if t.eof then Some Exited else None

let news t =
  while (not t.eof) && is_readable t 0. do read_once t done;
  List.of_seq (Queue.to_seq t.queue) @ if t.eof then [ Exited ] else []

let stop t =
  match t.held with
  | None -> []
  | Some held ->
    let pid = Lifeline.pid held in
    (try Unix.kill pid Sys.sigterm with Unix.Unix_error _ -> ());
    (* it ends when dune has, and sees to that *)
    let rec wait () = try ignore (Unix.waitpid [] pid) with Unix.Unix_error (Unix.EINTR, _, _) -> wait () | Unix.Unix_error _ -> () in
    wait ();
    Lifeline.close held;
    let of_event = function Settled_build { triggers; _ } -> triggers | Build_started | Exited -> [] in
    let unheard = List.concat_map of_event (news t) @ List.rev t.triggers in
    t.held <- None;
    t.eof <- true;
    (try Unix.close t.fd with Unix.Unix_error _ -> ());
    unheard

(* a watcher of a pipe, and what writes into it as dune would; [f] closes it when dune ends *)
let%fixture watching f =
  let rd, wr = Unix.pipe ~cloexec:true () in
  let says text = ignore (Unix.write_substring wr text 0 (String.length text)) in
  Fun.protect ~finally:(fun () -> Unix.close rd) (fun () -> f (of_fd rd) says (fun () -> Unix.close wr))

let%fixture rec next ?(tries = 3) t = if tries = 0 then None else match poll t ~timeout:0.01 with Some e -> Some e | None -> next ~tries:(tries - 1) t

let%test_unit "a build is told when it begins and when it ends, however its lines arrive" =
  watching @@ fun t says ends ->
  says "********** NEW BUILD (a.ml changed) **********\n";
  Hunt_unit.check "it begins" (next t = Some Build_started);
  Hunt_unit.check "a moment ago" (match since t with Some began -> now () -. began < 5. | None -> false);
  says "Succ";
  Hunt_unit.check "a part of a line says nothing" (poll t ~timeout:0. = None);
  says "ess, waiting for filesystem changes...\n";
  Hunt_unit.check "it ends" (match next t with Some (Settled_build { outcome = Ok; _ }) -> true | _ -> false);
  Hunt_unit.check "and nothing builds any more" (since t = None);
  says "Had 2 errors, waiting for filesystem changes...";
  ends ();
  Hunt_unit.check "a last line that does not end is heard, too" (match next t with Some (Settled_build { outcome = Errors 2; _ }) -> true | _ -> false)

(* for who does something else meanwhile, and wants to know whether that is still wanted *)
let%test_unit "news: what will be told next, which is still told afterwards" =
  watching @@ fun t says ends ->
  let is_first = function Some (Settled_build { outcome = Ok; triggers = [ "a.ml changed" ]; _ }) -> true | _ -> false in
  Hunt_unit.check "nothing yet, and nobody waits for it" (news t = []);
  says "********** NEW BUILD (a.ml changed) **********\nSuccess, waiting for filesystem changes...\n";
  says "********** NEW BUILD (b.ml changed) **********\n";
  let all = news t in
  Hunt_unit.check "a build, and that the next one runs"
    (List.length all = 3 && List.hd all = Build_started && is_first (List.nth_opt all 1) && List.nth all 2 = Build_started);
  Hunt_unit.check "asked again, the same" (news t = all);
  Hunt_unit.check "and all of it is still polled" (poll t ~timeout:0. = Some Build_started && is_first (poll t ~timeout:0.));
  ends ();
  Hunt_unit.check "dune has ended" (news t = [ Build_started; Exited ])

(* the dev server reads all there is without waiting, and stops at Exited *)
let%test "once dune has ended it has ended, however often one asks" =
  watching (fun t _says ends -> ends (); poll t ~timeout:0. = Some Exited && poll t ~timeout:0. = Some Exited)

let%test "the last words of dune are what it said since its last build" =
  watching @@ fun t says ends ->
  let why = "Error: A running dune (pid: 4711) instance has locked the build directory." in
  says ("File \"a.ml\", line 1:\nError: Unbound value b\nHad 1 error, waiting for filesystem changes...\n" ^ why);
  ends ();
  let rec to_the_end n = n > 0 && match poll t ~timeout:0.01 with Some Exited -> true | _ -> to_the_end (n - 1) in
  to_the_end 10 && last_words t = [ why ]
