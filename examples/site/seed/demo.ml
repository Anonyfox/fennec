(* Two tasks and two tickets to look at, and alice, who can sign in. *)

let seed () =
  List.iter (fun title -> ignore (Task.create { Task.id = ""; title; body = "" })) [ "Buy milk"; "Walk the dog" ];
  List.iter (fun subject -> ignore (Tickets.open_ticket subject)) [ "Printer on fire"; "Coffee machine down" ];
  match Fennec.Accounts.(create_user (current ())) ~username:"alice" ~email:"alice@example.com" ~password:"correct-horse" () with
  | Ok _ -> ()
  | Error why -> failwith (Fennec.Accounts.string_of_error why)
