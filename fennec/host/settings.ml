type kind = Needed | Default of string | Optional
type one = { name : string; is_secret : bool; kind : kind; dev : string option; is_readable : string -> bool }

let known : one list ref = ref []
let is_open = ref false
let opened () = is_open := true

let said name = match Option.map String.trim (Sys.getenv_opt name) with Some "" -> None | value -> value

let is_name name =
  name <> "" && (not (name.[0] >= '0' && name.[0] <= '9')) && String.for_all (function 'A' .. 'Z' | '0' .. '9' | '_' -> true | _ -> false) name

(* a few settings of its own, and an environment that says this *)
let%fixture among ?(mode = "production") said f =
  let before = !known in
  known := [];
  Fun.protect
    ~finally:(fun () -> known := before; is_open := false)
    (fun () -> Hunt_unit.with_env ([ ("FENNEC_ENV", mode); ("FENNEC_SECRET", "0123456789abcdef") ] @ said) f)

let%fixture asked_for (_ : unit -> _) = ()
let%fixture why f = match f () with _ -> "nothing" | exception (Failure why | Invalid_argument why) -> why

let declare one =
  if not (is_name one.name) then invalid_arg (Printf.sprintf "a setting is called like STRIPE_KEY, and not %S" one.name);
  if String.starts_with ~prefix:"FENNEC_" one.name then invalid_arg (Printf.sprintf "%s: names with FENNEC_ are Fennec's own" one.name);
  if !is_open then
    invalid_arg (Printf.sprintf "the setting %s is declared while the server runs. It belongs at the top of a file, so the start can say that it is missing" one.name);
  known := one :: !known

let in_code ~is_dev one = match one.kind with _ when is_dev && one.dev <> None -> one.dev | Default value -> Some value | Needed | Optional -> None

(* how it is, and the sentence if that is not enough *)
type state = Said | In_code | Unset | Wrong of string

let state ~is_dev one =
  match said one.name with
  | Some value when not (one.is_readable value) -> Wrong (one.name ^ " cannot be read")
  | Some value when one.is_secret && (not is_dev) && one.dev = Some value -> Wrong (one.name ^ " is the one of development, which anybody can read in the code")
  | Some _ -> Said
  | None -> if in_code ~is_dev one <> None then In_code else if one.kind = Optional then Unset else Wrong (one.name ^ " is not set")

let why_not one =
  match state ~is_dev:(Paw.Setting.is_dev ()) one with
  | Wrong why -> why
  | _ -> one.name ^ ": what the code has for it cannot be read"

let setting_as read ?default ?dev name =
  let one = { name; is_secret = false; kind = (match default with None -> Needed | Some value -> Default value); dev; is_readable = (fun value -> read value <> None) } in
  List.iter (fun value -> if read value = None then invalid_arg (Printf.sprintf "%s: %S, which the code has for it, cannot be read" name value)) (List.filter_map Fun.id [ default; dev ]);
  declare one;
  fun () ->
    let value = match said name with None -> in_code ~is_dev:(Paw.Setting.is_dev ()) one | value -> value in
    match Option.bind value read with Some value -> value | None -> failwith (why_not one)

let setting ?default ?dev name = setting_as Option.some ?default ?dev name

let setting_opt name =
  declare { name; is_secret = false; kind = Optional; dev = None; is_readable = (fun _ -> true) };
  fun () -> said name

let secret ?dev name =
  let one = { name; is_secret = true; kind = Needed; dev; is_readable = (fun _ -> true) } in
  declare one;
  fun () ->
    match (said name, in_code ~is_dev:(Paw.Setting.is_dev ()) one) with
    | Some value, _ | None, Some value -> value
    | None, None -> failwith (why_not one)

let%test "what is said counts, then what the code has" =
  among [ ("COUNTRY", "AT"); ("CITY", ""); ("SEATS", " 7 "); ("SEARCH", "") ] @@ fun () ->
  let country = setting ~default:"DE" "COUNTRY" and city = setting ~default:"Berlin" "CITY" and seats = setting_as int_of_string_opt "SEATS" in
  country () = "AT" && city () = "Berlin" && seats () = 7 && (setting_opt "SEARCH") () = None

let%test "in development there is one for development" =
  let key () = secret ~dev:"sk_dev" "KEY" in
  among ~mode:"development" [ ("KEY", "") ] (fun () -> (key ()) () = "sk_dev") && among [ ("KEY", "") ] (fun () -> why (key ()) = "KEY is not set")

let%test "a name is one, and is declared before the server begins" =
  among [] @@ fun () ->
  let refused name = why (fun () -> setting name) in
  let other = refused "stripe key" and ours = refused "FENNEC_PORT" in
  opened ();
  Hunt_unit.contains other "STRIPE_KEY" && Hunt_unit.contains ours "Fennec's own" && Hunt_unit.contains (refused "LATE") "at the top of a file"

let%test "a default that cannot be read is told at once" = among [] (fun () -> Hunt_unit.contains (why (fun () -> setting_as int_of_string_opt ~default:"many" "SEATS")) {|"many"|})

(* One that several files need is declared by each; the strictest counts. *)
let all () =
  List.sort_uniq (fun a b -> compare a.name b.name) !known
  |> List.map (fun one ->
         let several = List.filter (fun other -> other.name = one.name) !known in
         match List.find_opt (fun other -> match state ~is_dev:(Paw.Setting.is_dev ()) other with Wrong _ -> true | _ -> false) several with
         | Some strict -> strict
         | None -> one)

(* Paw asks for its own when it starts to listen, which is after the migrations *)
let own_secret () = match Paw.Secret.check () with () -> None | exception Invalid_argument why -> Some why

(* where the data is has to be said: a guess would be a folder that is gone with the next container *)
let no_place ~stores = stores && said "MONGO_URL" = None

let wrong ?(stores = false) () =
  let is_dev = Paw.Setting.is_dev () in
  List.filter_map (fun one -> match state ~is_dev one with Wrong why -> Some why | _ -> None) (all ()) @ Option.to_list (own_secret ())
  @ if no_place ~stores then [ "MONGO_URL is not set, and this app keeps data: burrow:///var/lib/shop is a folder that outlives the server, mongodb://… a server" ] else []

let%test "all that is wrong is told at once, and no value" =
  among [ ("KEY", "sk_dev"); ("SEATS", "many"); ("CITY", ""); ("SEARCH", "") ] @@ fun () ->
  asked_for (secret ~dev:"sk_dev" "KEY");
  asked_for (setting_as int_of_string_opt "SEATS");
  asked_for (setting ~dev:"Berlin" "CITY");
  asked_for (setting ~default:"Berlin" "CITY");
  asked_for (setting_opt "SEARCH");
  wrong () = [ "CITY is not set"; "KEY is the one of development, which anybody can read in the code"; "SEATS cannot be read" ]

let ours =
  [ ("MONGO_URL", "where the data is: burrow://<folder> keeps it here, mongodb://… is a server, :memory: forgets it");
    ("FENNEC_SECRET", "signs sessions, forms and accounts: 16 bytes or more, the same for every server, as `openssl rand -base64 32` gives it");
    ("FENNEC_SECRET_BEFORE", "what it was before, while it is changed: what was signed with that still counts");
    ("FENNEC_PORT", "where it listens. Without it $PORT, and then 443, or 80 without a certificate");
    ("FENNEC_HOST", "the address to listen at. Without it every one of the machine; 127.0.0.1 behind a proxy on the same machine");
    ("FENNEC_URL", "how the app is called from outside, for links in mails: https://shop.example. FENNEC_URL_<ENDPOINT> for each of several");
    ("MAIL_URL", "the mail server: smtps://user:password@host. Without it mails are only written into the log");
    ("FENNEC_ACME_DIR", "with ~acme: the folder of the certificates, ~/.local/state/fennec/acme. It has to outlive the server, so in a container it is a volume");
    ("FENNEC_ENV", "development, to try a release as if it were one of those. It is in production without a word") ]

let table ?(stores = false) () =
  let is_dev = Paw.Setting.is_dev () in
  let line name how = Printf.sprintf "  %-22s %s\n" name how in
  let how one =
    let what = if one.is_secret then "secret, " else "" in
    match state ~is_dev one with
    | Said -> what ^ "set"
    | In_code -> what ^ "as in the code"
    | Unset -> what ^ "not set, and it can do without"
    | Wrong _ when said one.name = None -> what ^ "NEEDED, and not set"
    | Wrong why -> what ^ String.sub why (String.length one.name + 1) (String.length why - String.length one.name - 1)
  in
  let theirs = String.concat "" (List.map (fun one -> line one.name (how one)) (all ())) in
  let is_wrong = own_secret () <> None in
  let own (name, what) =
    line name ((if (name = "FENNEC_SECRET" && is_wrong) || (name = "MONGO_URL" && no_place ~stores) then "NEEDED. " else if said name <> None then "set. " else "") ^ what)
  in
  (if theirs = "" then "" else theirs ^ "\n") ^ String.concat "" (List.map own ours)

let%test "an app that keeps data says so when nobody has said where" =
  let told said ~stores = among [ ("MONGO_URL", said) ] (fun () -> (wrong ~stores () <> [], Hunt_unit.contains (table ~stores ()) "MONGO_URL              NEEDED")) in
  told "" ~stores:true = (true, true) && told "" ~stores:false = (false, false) && told ":memory:" ~stores:true = (false, false)

let%test "the table says how each is, without its value" =
  among [ ("KEY", "sk_live_1"); ("CITY", ""); ("SEARCH", ""); ("COUNTRY", "") ] @@ fun () ->
  asked_for (secret "KEY");
  asked_for (setting "CITY");
  asked_for (setting_opt "SEARCH");
  asked_for (setting ~default:"DE" "COUNTRY");
  match String.split_on_char '\n' (table ()) with
  | city :: country :: key :: search :: "" :: _ ->
    let is line name how = String.ends_with ~suffix:how line && String.starts_with ~prefix:("  " ^ name ^ " ") line in
    is city "CITY" "NEEDED, and not set" && is country "COUNTRY" "as in the code" && is key "KEY" "secret, set" && is search "SEARCH" "it can do without"
    && not (Hunt_unit.contains (table ()) "sk_live_1")
  | _ -> false
