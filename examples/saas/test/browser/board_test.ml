(* THE crown test of the SaaS archetype: two packmates on one board in two fully isolated browsers (own
   cookies, own socket — [another]). A card dragged in one lands in the other's column with no reload;
   the keyboard way (the nudge buttons) does the same; both see each other in the presence row; a
   scout's board has no handles to change anything. Each certifies the whole loop: method → tenancy
   check → collection write → pack-scoped publication → client store → Fur signal → DOM. *)
open Hunt.Browser

(* the seeded accounts (seed/demo.ml) sign in on the app endpoint and land on their pack's boards *)

module E2e = Fennec_e2e.Make (Hunt)
let sign_in who page =
  page
  |> remembered who (fun page ->
         page
         |> goto ~endpoint:"app" "/login"
         |> fill "input[name=login]" who
         |> fill "input[name=password]" "open-sesame"
         |> click "form[action='/login'] button[type=submit]"
         |> expect_url "/p/")
  |> E2e.hydrated

(* from the pack's boards to its first board, live *)
let open_board page = page |> click "[data-board-link]" |> expect_url "/b/" |> wait_visible "section.lane"

let card title = "li[data-title='" ^ title ^ "']"
let lane name = "section.lane[data-name='" ^ name ^ "']"

let%browser "a card dragged in one browser moves in the other — live" = fun sable ->
  let rumi = another ~name:"rumi" sable in
  let sable = sable |> sign_in "sable" |> open_board and rumi = rumi |> sign_in "rumi" |> open_board in
  (* both are here *)
  sable |> expect_count "[data-here] [data-who]" 2 |> ignore;
  rumi |> expect_count "[data-here] [data-who]" 2 |> ignore;
  (* sable drags "Order lantern oil" onto Digging's drop zone *)
  sable |> drag (card "Order lantern oil") (lane "Digging" ^ " [data-drop=end]") |> expect_text (lane "Digging") "Order lantern oil" |> ignore;
  (* … and it moves on rumi's screen, pushed over the socket, with the feed saying who did it *)
  rumi |> expect_text (lane "Digging") "Order lantern oil" |> expect_text "[data-feed]" "sable moved “Order lantern oil” to Digging" |> ignore

let%browser "the keyboard way: a nudge button moves the card, and the other side sees it" = fun sable ->
  let rumi = another ~name:"rumi" sable in
  let sable = sable |> sign_in "sable" |> open_board and rumi = rumi |> sign_in "rumi" |> open_board in
  (* focus the card's ▶ and press Enter — the button a keyboard user tabs to *)
  sable |> press (card "Survey the north slope" ^ " [data-move=right]") "Enter" |> expect_text (lane "Digging") "Survey the north slope" |> ignore;
  rumi |> expect_text (lane "Digging") "Survey the north slope" |> ignore;
  (* rumi adds a card; it appears for sable *)
  rumi |> type_enter (lane "To dig" ^ " .compose input") "Patch the east wall" |> ignore;
  sable |> expect_text (lane "To dig") "Patch the east wall" |> ignore

let%browser "a scout's board can be read, not changed" = fun kit ->
  kit
  |> sign_in "kit"
  |> open_board
  |> expect_text (lane "To dig") "Second exit for the east den"
  |> expect_count "[data-move]" 0
  |> expect_count ".compose" 0
  |> expect_count "li[data-card][draggable=true]" 0
  |> ignore
