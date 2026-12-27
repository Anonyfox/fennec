type t =
  | Serve of { accept_newer : bool }
  | Migrate of { accept_newer : bool }
  | Run of { migration : string; dry : bool }
  | Accounts of string list
  | Settings
  | Collections
  | Check
  | Say of string
  | Refuse of string

let usage =
  "without anything, it serves.\n\
  \  migrate                          bring the database up to date, and end. Serving does that by itself\n\
  \  run <migration> [--dry]          run one that is marked [@by_hand]; with --dry only say what it would change\n\
  \  accounts create|grant|revoke …   see `accounts`\n\
  \  settings                         what it reads from its environment, and whether something is missing\n\
  \  collections                      what each collection holds, as `fennec release` compares it with the release before\n\
  \  check                            start on an empty database in memory, ask for each page, and end: whether it is a server at all\n\
  \  --accept-newer                   start although the database has seen a newer program"

let asked = function
  | [] -> Serve { accept_newer = false }
  | [ "--accept-newer" ] -> Serve { accept_newer = true }
  | [ "migrate" ] -> Migrate { accept_newer = false }
  | [ "migrate"; "--accept-newer" ] -> Migrate { accept_newer = true }
  | "run" :: rest when List.length (List.filter (( <> ) "--dry") rest) = 1 && not (List.exists (fun word -> word <> "--dry" && String.starts_with ~prefix:"-" word) rest) ->
    Run { migration = List.find (( <> ) "--dry") rest; dry = List.mem "--dry" rest }
  | "accounts" :: rest -> Accounts rest
  | [ "settings" ] -> Settings
  | [ "collections" ] -> Collections
  | [ "check" ] -> Check
  | [ ("help" | "--help" | "-h") ] -> Say usage
  | several -> Refuse (Printf.sprintf "it does not know `%s`.\n%s" (String.concat " " several) usage)

let%test "what is asked for" =
  let asked text = asked (List.filter (( <> ) "") (String.split_on_char ' ' text)) in
  asked "" = Serve { accept_newer = false } && asked "--accept-newer" = Serve { accept_newer = true } && asked "run --dry prices" = Run { migration = "prices"; dry = true }
  && asked "check" = Check && asked "collections" = Collections && asked "run prices" = Run { migration = "prices"; dry = false } && asked "accounts grant ada admin" = Accounts [ "grant"; "ada"; "admin" ]
  && List.for_all (fun text -> match asked text with Refuse _ -> true | _ -> false) [ "run"; "run --dry"; "serve"; "--port 80" ]
