type who = Everybody | A_role | Somebody
type t = { who : who; looks_at : string list; opened : bool }

let who_of = function "public" -> Everybody | "may" | "in_role" -> A_role | _ -> Somebody

let is_of_a_name = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' | '.' -> true | _ -> false
let word text = let n = String.length text in let rec stop at = if at < n && is_of_a_name text.[at] then stop (at + 1) else at in String.sub text 0 (stop 0)

let rec head text =
  let text = String.trim text in
  if String.starts_with ~prefix:"(" text then head (String.sub text 1 (String.length text - 1))
  else match word text with "opened" -> (true, snd (head (String.sub text 6 (String.length text - 6)))) | word -> (false, word)

let of_source source =
  Option.map
    (fun (looks_at, says) -> let opened, word = head says in ({ who = who_of word; looks_at; opened }, says))
    (Says.function_ source ~name:"access")

let asked all = List.fold_left (fun before one -> if one.opened then [ one ] else one :: before) [] all
let by_role all = List.exists (fun one -> one.who = A_role) (asked all)

let unproved all parts =
  let asked = asked all in
  let looks_at part = List.exists (fun one -> List.mem part one.looks_at || List.mem "conn" one.looks_at) asked in
  if List.for_all (fun one -> one.who = Everybody) asked then [] else List.filter (fun part -> not (looks_at part)) parts

let to_string t =
  String.concat " " (((if t.opened then "opened-" else "") ^ match t.who with Everybody -> "everybody" | A_role -> "a-role" | Somebody -> "somebody") :: t.looks_at)

let of_string text =
  match String.split_on_char ' ' text with
  | [] -> None
  | who :: looks_at ->
    let opened = String.starts_with ~prefix:"opened-" who in
    let who = if opened then String.sub who 7 (String.length who - 7) else who in
    Option.map (fun who -> { who; looks_at; opened }) (List.assoc_opt who [ ("everybody", Everybody); ("a-role", A_role); ("somebody", Somebody) ])

let%fixture of_ source = fst (Option.get (of_source source))

let%test "it is read as it is written" =
  let is ?(opened = false) ?(looks_at = []) who source = of_ source = { who; looks_at; opened } in
  is Everybody "let access = public" && is Somebody "let access = signed_in\nlet x = 1" && is A_role "let access = may ~why:\"no\" Access.write"
  && is A_role "let access = in_role Roles.admin" && is ~opened:true Everybody "let access = opened public" && is ~opened:true Somebody "let access ~id = opened (Access.order ~id)" ~looks_at:[ "id" ]
  && is Somebody "let access ~den:(id : string) ~conn () =\n  let me = Access.me conn in\n  me\nlet a ~b = 1" ~looks_at:[ "den"; "conn" ]
  && is Somebody "let access ~id:_ = signed_in ()" ~looks_at:[ "id" ] && of_source "let view = 1" = None

let%test "what comes back is what was said" =
  List.for_all (fun source -> of_string (to_string (of_ source)) = Some (of_ source)) [ "let access = public"; "let access ~a ~b = opened (x ~a ~b)"; "let access = may read" ]

let%test "a part is proved where one of those that are asked looks at it, or where all may have it" =
  let signed_in = of_ "let access = signed_in" and pack = of_ "let access ~pack = Access.mate pack" and all = of_ "let access = public" in
  unproved [ signed_in ] [ "id" ] = [ "id" ] && unproved [ signed_in; pack ] [ "pack"; "card" ] = [ "card" ] && unproved [ all ] [ "id" ] = []
  && unproved [ signed_in; of_ "let access = opened public" ] [ "token" ] = [] && unproved [ of_ "let access ~conn = by_key conn" ] [ "id" ] = [] && unproved [] [ "id" ] = []
