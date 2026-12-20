(* The pure rules the browser and the server both run (collections/ ships to the browser, so they are
   tested here rather than inline). *)

let check msg c = if c then Printf.printf "  ok: %s\n%!" msg else (Printf.printf "  FAIL: %s\n%!" msg; exit 1)

let pack plan : Pack.t = { id = "p"; name = "Sandstone"; plan; created_at = 0.; digest_at = 0. }

let () =
  print_endline "ranks";
  check "an empty column starts at one step" (Rank.between None None = Rank.step);
  check "the end goes a step past the last" (Rank.between (Some 2048.) None = 3072.);
  check "the top goes a step before the first" (Rank.between None (Some 1024.) = 0.);
  check "between two is halfway" (Rank.between (Some 1024.) (Some 2048.) = 1536.);
  check "a slot at the end sits after the last" (Rank.slot [ 1.; 2.; 3. ] None = (Some 3., None));
  check "a slot above a card sits between it and the one above" (Rank.slot [ 1.; 2.; 3. ] (Some 2.) = (Some 1., Some 2.));
  check "a slot above the first has nothing above" (Rank.slot [ 1.; 2. ] (Some 1.) = (None, Some 1.));
  (* halving the same gap: the column needs re-spacing long before precision runs out *)
  let rec squeeze lo hi n = if Rank.needs_respace (Some lo) (Some hi) then n else squeeze lo (Rank.between (Some lo) (Some hi)) (n + 1) in
  let n = squeeze 1024. 2048. 0 in
  check (Printf.sprintf "a gap halved %d times asks for re-spacing, well before doubles give out" n) (n > 20 && n < 52);
  check "re-spacing evens the ranks out" (Rank.respaced 3 = [ 1024.; 2048.; 3072. ]);

  print_endline "the plan";
  check "a free pack gets one board" (Plan.can_add_board (pack Free) ~boards:0 = Ok () && Result.is_error (Plan.can_add_board (pack Free) ~boards:1));
  check "the refusal is the sentence the UI shows" (Plan.can_add_board (pack Free) ~boards:1 = Error Plan.board_limit_reached);
  check "a pending upgrade keeps the free limits" (Result.is_error (Plan.can_add_board (pack Awaiting_provider) ~boards:1));
  check "pro has no board limit" (Plan.can_add_board (pack Pro) ~boards:40 = Ok ());
  check "pending invites hold a seat" (Plan.can_invite (pack Free) ~members:3 ~pending:1 = Ok () && Plan.can_invite (pack Free) ~members:3 ~pending:2 = Error Plan.member_limit_reached);
  check "joining needs a free seat" (Plan.can_join (pack Free) ~members:4 = Ok () && Result.is_error (Plan.can_join (pack Free) ~members:5));
  check "pro packs grow" (Plan.can_invite (pack Pro) ~members:50 ~pending:9 = Ok ());

  print_endline "due days";
  check "a day is YYYY-MM-DD, or none" (Card.valid_due "2026-12-24" && Card.valid_due "" && not (Card.valid_due "24.12.2026"));
  check "months and days are real ones" ((not (Card.valid_due "2026-13-01")) && not (Card.valid_due "2026-12-32"));
  check "days compare as strings" ("2026-12-24" < "2027-01-02");

    print_endline "days";
  check "a timestamp's UTC day, by arithmetic (matches the clock library across eras)"
    (List.for_all
       (fun t ->
         let tm = Unix.gmtime t in
         Fur.Time.date t = Printf.sprintf "%04d-%02d-%02d" (tm.tm_year + 1900) (tm.tm_mon + 1) tm.tm_mday)
       [ 0.; 86_399.; 86_400.; 951_782_400. (* 2000-02-29 *); 1_797_736_962.; 4_107_542_400. (* 2100-03-01 *); -86_400. ]);
  check "a due day is a real day" (Card.valid_due "2028-02-29" && not (Card.valid_due "2027-02-29") && not (Card.valid_due "2026-04-31"));
  check "urgency reads a due day against today"
    (Card.urgency ~today:"2026-12-21" "2026-12-20" = Overdue && Card.urgency ~today:"2026-12-21" "2026-12-21" = Today
     && Card.urgency ~today:"2026-12-21" "2027-01-02" = Upcoming && Card.urgency ~today:"2026-12-21" "" = No_date);
print_endline "wire names";
  let wire codec v = Sift.encode_json codec v in
  check "a role's slug is its wire name (the members form posts it as-is)"
    (List.for_all (fun r -> wire Mate.role_codec r = "\"" ^ Mate.role_slug r ^ "\"") Mate.roles);
  check "the plan's wire names" (wire Pack.plan_codec Awaiting_provider = "\"awaiting-provider\"" && wire Pack.plan_codec Pro = "\"pro\"")
