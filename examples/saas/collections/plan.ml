(* The entitlements — what each plan allows, decided HERE and nowhere else. The server's workflows refuse
   with these words when a limit is reached (even if someone bypasses the UI), and the UI renders the very
   same words next to the disabled button — one source of truth, so a limit is never a silent failure.

     Free   1 board, 5 members (pending invites hold a seat)
     Pro    unlimited

   A pack whose upgrade awaits the payment provider keeps the Free limits until the provider confirms. *)

let free_boards = 1
let free_members = 5

let unlimited (p : Pack.t) = p.plan = Pro

let%fixture pack plan : Pack.t = { id = "p"; name = "Sandstone"; plan; created_at = 0.; digest_at = 0. }

let board_limit_reached = Printf.sprintf "Free packs get %d board — upgrade to Pro for as many as you like" free_boards
let member_limit_reached = Printf.sprintf "Free packs get %d members — upgrade to Pro to grow the pack" free_members

(* may [p] open another board, holding [boards] already? *)
let can_add_board (p : Pack.t) ~boards = if unlimited p || boards < free_boards then Ok () else Error board_limit_reached

let%test "a free pack has one board, also while its upgrade is on the way, and a paying one as many as it likes" =
  can_add_board (pack Free) ~boards:0 = Ok () && can_add_board (pack Free) ~boards:1 = Error board_limit_reached
  && can_add_board (pack Awaiting_provider) ~boards:1 = Error board_limit_reached && can_add_board (pack Pro) ~boards:40 = Ok ()

(* may [p] invite one more, with [members] in and [pending] invites out? *)
let can_invite (p : Pack.t) ~members ~pending =
  if unlimited p || members + pending < free_members then Ok () else Error member_limit_reached

let%test "whoever is invited has a seat already" =
  can_invite (pack Free) ~members:3 ~pending:1 = Ok () && can_invite (pack Free) ~members:3 ~pending:2 = Error member_limit_reached
  && can_invite (pack Pro) ~members:50 ~pending:9 = Ok ()

(* may one more member join (an invite being accepted)? its own invite's seat is already counted *)
let can_join (p : Pack.t) ~members = if unlimited p || members < free_members then Ok () else Error member_limit_reached

let%test "one joins where a seat is free" = can_join (pack Free) ~members:4 = Ok () && can_join (pack Free) ~members:5 = Error member_limit_reached
