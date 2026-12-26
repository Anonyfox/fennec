(* Somebody to sign in with at the back room. A shop that is open to the public makes its own on the machine:
   echo "$PW" | ./server accounts create alice --role admin *)

module Accounts = Fennec.Accounts

let seed () =
  let accounts = Accounts.current () in
  match Accounts.create_user accounts ~username:"shopkeeper" ~email:"shopkeeper@fennec-supply.example" ~password:"open-sesame" () with
  | Ok user -> ignore (Accounts.grant_role accounts user.id Accounts.Roles.Role.admin)
  | Error why -> failwith (Accounts.string_of_error why)
