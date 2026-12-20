(* The entitlements — what each plan allows, decided HERE and nowhere else. The server's workflows refuse
   with these words when a limit is reached (even if someone bypasses the UI), and the UI renders the very
   same words next to the disabled button — one source of truth, so a limit is never a silent failure.

     Free   1 board, 5 members (pending invites hold a seat)
     Pro    unlimited

   A pack whose upgrade awaits the payment provider keeps the Free limits until the provider confirms. *)

let free_boards = 1
let free_members = 5

let unlimited (p : Pack.t) = p.plan = Pro

let board_limit_reached = Printf.sprintf "Free packs get %d board — upgrade to Pro for as many as you like" free_boards
let member_limit_reached = Printf.sprintf "Free packs get %d members — upgrade to Pro to grow the pack" free_members

(* may [p] open another board, holding [boards] already? *)
let can_add_board (p : Pack.t) ~boards = if unlimited p || boards < free_boards then Ok () else Error board_limit_reached

(* may [p] invite one more, with [members] in and [pending] invites out? *)
let can_invite (p : Pack.t) ~members ~pending =
  if unlimited p || members + pending < free_members then Ok () else Error member_limit_reached

(* may one more member join (an invite being accepted)? its own invite's seat is already counted *)
let can_join (p : Pack.t) ~members = if unlimited p || members < free_members then Ok () else Error member_limit_reached
