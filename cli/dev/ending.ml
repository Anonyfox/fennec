(* See ending.mli. *)

let all : (unit -> unit) list ref = ref []
let add f = all := f :: !all
let begun = ref false

let has_begun () = !begun

let now ?(code = 0) ?(instead = ignore) () =
  let is_first = not !begun in
  if not !begun then begin
    begun := true;
    List.iter (fun f -> try f () with _ -> ()) !all
  end;
  if is_first then instead ();
  exit code

let on_signals ?(by_hand = ignore) () =
  let leads_here = Sys.Signal_handle (fun _ -> now ()) in
  Sys.set_signal Sys.sigterm leads_here;
  Sys.set_signal Sys.sigint (Signal_handle (fun _ -> by_hand (); now ()));
  (* started with nohup it outlives its terminal *)
  if Sys.signal Sys.sighup leads_here = Signal_ignore then Sys.set_signal Sys.sighup Signal_ignore
