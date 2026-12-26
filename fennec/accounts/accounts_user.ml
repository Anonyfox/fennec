(* What a user may look like: names and addresses in one form, and no user that has the same one twice. *)

open Accounts_types
open Accounts_secrets

let primary_email user =
  match user.emails with
  | email :: _ -> Some email.address
  | [] -> None

let normalize_user (u : user) =
  {
    u with
    username = Option.bind u.username nonblank_opt;
    roles =
      (match Roles.normalize_roles (Roles.role_names u.roles) with
      | Ok roles -> roles
      | Error _ -> u.roles);
    emails =
      List.filter_map
        (fun e ->
          match nonblank_opt e.address with
          | None -> None
          | Some address -> Some { e with address = normalize_email address })
        u.emails;
  }

let first_duplicate normalized xs =
  let seen = Hashtbl.create 8 in
  List.find_opt
    (fun x ->
      let k = normalized x in
      if Hashtbl.mem seen k then true
      else (
        Hashtbl.add seen k ();
        false))
    xs

let validate_user_shape (u : user) =
  if String.trim u.id = "" then Error (Invalid_user "User id cannot be blank")
  else if u.auth_epoch < 0 then Error (Invalid_user "auth_epoch cannot be negative")
  else
    match Roles.normalize_roles (Roles.role_names u.roles) with
    | Error e -> Error (Invalid_user (Roles.string_of_error e))
    | Ok _ -> (
      match List.find_opt (fun e -> normalize_email e.address = "") u.emails with
      | Some _ -> Error (Invalid_user "Email cannot be blank")
      | None -> (
      match List.find_opt (fun (strategy, _) -> String.trim strategy = "") u.services with
      | Some _ -> Error (Invalid_user "Service name cannot be blank")
      | None -> (
        match first_duplicate (fun e -> normalize_email e.address) u.emails with
        | Some e -> Error (Duplicate_email (normalize_email e.address))
        | None -> (
          match first_duplicate (fun (strategy, _) -> String.trim strategy) u.services with
          | Some (strategy, _) -> Error (Invalid_user ("Duplicate service: " ^ String.trim strategy))
          | None -> Ok ()))))
