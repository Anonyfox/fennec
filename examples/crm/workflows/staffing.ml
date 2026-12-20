(* Taking someone on: their account, their role in the policy, and their row in the staff roster — one
   workflow, so the three never disagree. The demo seed hires through it, and so can an operator:

     fennec console -e 'Staffing.hire ("lena", "lena@burrowbook.example", "a-long-passphrase", Staff.Rep)' *)

module Accounts = Fennec.Accounts

exception Refused of string

let[@workflow] hire ((handle : string), (email : string), (password : string), (role : Staff.role)) : Staff.t =
  let acc = Accounts.current () in
  let user =
    match Accounts.create_user acc ~username:handle ~email ~password () with
    | Ok u -> u
    | Error e -> raise (Refused ("Couldn't create the account: " ^ Accounts.string_of_error e))
  in
  (match Accounts.set_roles acc user.id [ Access.role_of_staff role ] with
   | Ok _ -> ()
   | Error e -> raise (Refused ("Couldn't set the role: " ^ Accounts.string_of_error e)));
  Staff.create { id = user.id; handle; role }

(* everyone who can own dens, for the owner filter and the reassign picker *)
let owners () = List.filter (fun (s : Staff.t) -> Staff.owns s.role) (Staff.where ~sort:Staff.([%sort handle asc]) [])

let owner_by_handle h = List.find_opt (fun (s : Staff.t) -> String.lowercase_ascii s.handle = String.lowercase_ascii (String.trim h)) (owners ())
