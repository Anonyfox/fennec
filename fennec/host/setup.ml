(* Paw calls its settings PAW_…, its cookies _paw_…, and the keys that it derives by its own name. In an app of Fennec they have
   Fennec's, as they always had: whoever is signed in stays so. This runs when the program is loaded, before anybody asks. *)

let () =
  Paw.Setting.belongs_to "fennec";
  (* what FENNEC_SECRET was called before *)
  match (Paw.Setting.get "SECRET", Sys.getenv_opt "FENNEC_ACCOUNTS_SECRET") with
  | None, Some secret when secret <> "" -> Unix.putenv "FENNEC_SECRET" secret
  | _ -> ()

(* The command shows the requests itself, and wants them as lines that it can read. *)
let () = if Paw.Setting.switch "DEV_UI" = Ok (Some true) then Paw.Logger.prefer (Own Dev_proto.http_line)

let%test "the variables of an app are Fennec's" = Paw.Setting.name "SECRET" = "FENNEC_SECRET"

(* The keys of a session are what they were before Paw was a package of its own. *)
let%test "a key is the same for ever" =
  Unix.putenv "FENNEC_SECRET" "0123456789abcdef0123456789abcdef";
  String.concat "" (List.map (fun c -> Printf.sprintf "%02x" (Char.code c)) (List.of_seq (String.to_seq (Paw.Secret.derive "session")))) = "6dafb79dc0ef795354b0b274ce5a2a3edb419fb957494077f7883f42079abee3"
