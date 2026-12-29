let around : ([ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t * float Eio.Time.clock_ty Eio.Resource.t) option Atomic.t = Atomic.make None
let are net clock = Atomic.set around (Some ((net :> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t), (clock :> float Eio.Time.clock_ty Eio.Resource.t)))

let get what =
  match Atomic.get around with
  | Some both -> both
  | None -> failwith (Printf.sprintf "Fennec.%s: nothing runs yet. Call it from code that runs under Fennec.serve or in a test under Fennec_testing.run: a method, a workflow, a seed" what)

let net () = fst (get "net")
let clock () = snd (get "clock")
let sleep seconds = Eio.Time.sleep (snd (get "sleep")) seconds

let%test "before anything runs it says who may call it" = match net () with exception Failure why -> String.starts_with ~prefix:"Fennec.net: nothing runs yet" why | _ -> false
