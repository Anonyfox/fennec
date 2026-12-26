(* A method that is not for everybody. [access] is asked first and gets what it wants to know by its name. What it returns is the proof, and
   goes to [call] behind what the browser has sent. *)
let nothing_to_echo = "echo: message must not be empty"

let access ~message =
  let me = signed_in () in
  if message = "" then forbidden nothing_to_echo;
  me

let call ~(message : string) _me : string = message
