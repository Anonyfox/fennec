(* The operator's accounts commands, built into every server binary: the deployed artifact is the one
   thing guaranteed to be on the box, so it is where an admin is provisioned —

     ./server accounts create alice --email a@x.io --role admin   (password: a pipe on stdin, or prompted)
     ./server accounts grant alice editor
     ./server accounts revoke alice editor

   {!Fennec.serve} dispatches here when argv[1] is "accounts", after booting the same runtime it serves
   on (MONGO_URL, the accounts config, the secret), and exits without opening a port. Creating or
   promoting a user is an operator act on the box — never an HTTP route. *)

module A = Fennec_accounts.Accounts

let usage =
  "usage: <server> accounts create <username> [--email <email>] [--role <role>]...\n\
  \       <server> accounts grant <username> <role>\n\
  \       <server> accounts revoke <username> <role>\n\
   The password of `create` is read from stdin (pipe it in, or type it at the hidden prompt)."

type cmd =
  | Create of { username : string; email : string option; roles : string list }
  | Grant of string * string
  | Revoke of string * string

(* pure argv → command, so the grammar is tested without a database *)
let parse = function
  | "create" :: username :: rest when username <> "" && username.[0] <> '-' ->
    let rec opts email roles = function
      | [] -> Ok (Create { username; email; roles = List.rev roles })
      | "--email" :: e :: rest -> opts (Some e) roles rest
      | "--role" :: r :: rest -> opts email (r :: roles) rest
      | flag :: _ -> Error ("unknown option " ^ flag)
    in
    opts None [] rest
  | [ "grant"; u; r ] -> Ok (Grant (u, r))
  | [ "revoke"; u; r ] -> Ok (Revoke (u, r))
  | _ -> Error "unknown command"

(* the argv tail when this process was started as an accounts command, else [None] *)
let requested () = match Array.to_list Sys.argv with _ :: "accounts" :: rest -> Some rest | _ -> None

let read_password () =
  if Unix.isatty Unix.stdin then begin
    prerr_string "password: ";
    flush stderr;
    let attrs = Unix.tcgetattr Unix.stdin in
    Unix.tcsetattr Unix.stdin Unix.TCSANOW { attrs with Unix.c_echo = false };
    Fun.protect ~finally:(fun () -> Unix.tcsetattr Unix.stdin Unix.TCSANOW attrs; prerr_newline ()) read_line
  end
  else read_line ()

let ( let* ) = Result.bind
let fail_with e = Error (A.string_of_error e)

let role name = Result.map_error A.Roles.string_of_error (A.Roles.Role.v name)

let user_named t username =
  match A.find_user t (A.By_username username) with
  | Ok (Some u) -> Ok u
  | Ok None -> Error (Printf.sprintf "no user named %S" username)
  | Error e -> fail_with e

(* Whoever may run this vouches for the address: it counts as verified, so nobody who can read the mails there has to prove that first and
   gets the account without its password then. *)
let create t ~username ~email ~roles ~password =
  let or_why made = Result.map_error A.string_of_error made in
  let* user = or_why (A.create_user t ~username ?email ~password ()) in
  let* _ = match email with Some address -> or_why (A.add_email t ~verified:true user.A.id address) | None -> Ok user in
  let* () = List.fold_left (fun acc r -> let* () = acc in or_why (Result.map ignore (A.grant_role t user.A.id r))) (Ok ()) roles in
  Ok (Printf.sprintf "created %s (%s)%s" username user.A.id
        (if roles = [] then "" else " with " ^ String.concat ", " (List.map A.Roles.Role.name roles)))

let exec t = function
  | Create { username; email; roles } ->
    let* roles = List.fold_right (fun r acc -> let* acc = acc in let* r = role r in Ok (r :: acc)) roles (Ok []) in
    let password = try read_password () with End_of_file -> "" in
    if password = "" then Error "no password given on stdin" else create t ~username ~email ~roles ~password
  | Grant (username, r) ->
    let* r = role r in
    let* u = user_named t username in
    let* _ = Result.map_error A.string_of_error (A.grant_role t u.A.id r) in
    Ok (Printf.sprintf "granted %s to %s" (A.Roles.Role.name r) username)
  | Revoke (username, r) ->
    let* r = role r in
    let* u = user_named t username in
    let* _ = Result.map_error A.string_of_error (A.revoke_role t u.A.id r) in
    Ok (Printf.sprintf "revoked %s from %s" (A.Roles.Role.name r) username)

(* run inside the booted runtime; returns the process exit code *)
let run args =
  match parse args with
  | Error why -> Printf.eprintf "accounts: %s\n%s\n%!" why usage; 2
  | Ok cmd -> (
    match exec (A.current ()) cmd with
    | Ok line -> print_endline line; 0
    | Error why -> Printf.eprintf "accounts: %s\n%!" why; 1)

let%test "parse: create with email and repeated roles" =
  parse [ "create"; "alice"; "--email"; "a@x.io"; "--role"; "admin"; "--role"; "editor" ]
  = Ok (Create { username = "alice"; email = Some "a@x.io"; roles = [ "admin"; "editor" ] })

let%test_unit "an account that is made here has a verified address and its roles" =
  let hasher = A.Password.{ hash = (fun ~password -> password); verify = (fun ~password ~hash -> password = hash); is_current = (fun ~hash:_ -> true) } in
  let t = A.make ~secret:"accounts-test-secret" ~store:(A.Store.memory ()) ~password_hasher:hasher () in
  let admin = Result.get_ok (role "admin") in
  let said = create t ~username:"alice" ~email:(Some "a@x.io") ~roles:[ admin ] ~password:"correct-horse" in
  let user = Result.get_ok (user_named t "alice") in
  Hunt_unit.check "what it says" (said = Ok ("created alice (" ^ user.A.id ^ ") with admin"));
  Hunt_unit.check "what there is" (List.map (fun (e : A.email) -> (e.address, e.verified)) user.A.emails = [ ("a@x.io", true) ] && A.has_role t user.A.id admin = Ok true)

let%test "parse: grant / revoke; a bad option or shape is an error" =
  parse [ "grant"; "bo"; "admin" ] = Ok (Grant ("bo", "admin"))
  && parse [ "revoke"; "bo"; "admin" ] = Ok (Revoke ("bo", "admin"))
  && Result.is_error (parse [ "create"; "bo"; "--colour"; "red" ])
  && Result.is_error (parse [ "create"; "--role"; "admin" ])
  && Result.is_error (parse [])
