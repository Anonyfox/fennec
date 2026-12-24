(* See ending.mli. *)

let all : (unit -> unit) list ref = ref []
let add f = all := f :: !all
let begun = ref false

let now ?(code = 0) () =
  if not !begun then begin
    begun := true;
    List.iter (fun f -> try f () with _ -> ()) !all
  end;
  exit code

let on_signals () =
  let leads_here = Sys.Signal_handle (fun _ -> now ()) in
  List.iter (fun signal -> Sys.set_signal signal leads_here) [ Sys.sigint; Sys.sigterm ];
  (* started with nohup it outlives its terminal *)
  if Sys.signal Sys.sighup leads_here = Signal_ignore then Sys.set_signal Sys.sighup Signal_ignore
