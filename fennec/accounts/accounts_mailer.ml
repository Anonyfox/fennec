module Mail = Fennec_mail

type template = Mail.Address.t -> url:string -> Mail.t

type templates = {
  verify_email : template;
  reset_password : template;
  enroll_account : template;
  login_code : Mail.Address.t -> code:string -> Mail.t;
  login_link : template;
}

(* ---- those that are there by themselves ---- *)

open Fur

let styled tag style children = h tag [ attr "style" style ] children
let line style words = styled "p" style [ text words ]
let intro = line "font-size:15px;line-height:1.5;margin:0 0 20px"

let button ~url says =
  let look = "display:inline-block;background:#2563eb;color:#ffffff;text-decoration:none;padding:10px 18px;border-radius:6px;font-size:15px" in
  styled "p" "margin:0 0 24px" [ h "a" [ attr "href" url; attr "style" look ] [ text says ] ]

let sheet ~site_name ~heading ~footer inside =
  styled "div" "font-family:system-ui,-apple-system,Arial,sans-serif;max-width:480px;margin:0 auto;padding:24px;color:#1a1a1a"
    ((styled "h1" "font-size:20px;font-weight:600;margin:0 0 16px" [ text heading ] :: inside)
    @ [ line "font-size:13px;color:#555;line-height:1.5;margin:0 0 16px" footer; line "font-size:12px;color:#888;margin:0" ("— " ^ site_name) ])

let default ?site_name ~from () =
  let from = Mail.Address.of_string from in
  let site_name = match (site_name, from.name) with Some name, _ | None, Some name -> name | None, None -> "Fennec" in
  let mail ~subject ~heading ~footer to_ inside = Mail.of_view ~from ~to_:[ to_ ] ~subject (sheet ~site_name ~heading ~footer inside) in
  { verify_email =
      (fun to_ ~url ->
        mail to_ ~subject:("Verify your email for " ^ site_name) ~heading:"Verify your email" ~footer:"If you did not create this account, you can ignore this email."
          [ intro (Printf.sprintf "Confirm your email address to finish setting up your %s account." site_name); button ~url "Verify email" ]);
    reset_password =
      (fun to_ ~url ->
        mail to_ ~subject:(Printf.sprintf "Reset your %s password" site_name) ~heading:"Reset your password"
          ~footer:"If you did not request this, you can ignore this email, and your password will not change."
          [ intro (Printf.sprintf "We received a request to reset your %s password." site_name); button ~url "Reset password" ]);
    enroll_account =
      (fun to_ ~url ->
        mail to_ ~subject:("You're invited to " ^ site_name) ~heading:("Welcome to " ^ site_name) ~footer:"This link will expire after a while."
          [ intro "You have been invited. Set a password to activate your account."; button ~url "Set your password" ]);
    login_code =
      (fun to_ ~code ->
        mail to_ ~subject:(Printf.sprintf "Your %s sign-in code" site_name) ~heading:"Your sign-in code"
          ~footer:"It expires shortly. If you did not request it, you can ignore this email."
          [ intro (Printf.sprintf "Use this code to finish signing in to %s:" site_name); line "font-size:30px;font-weight:700;letter-spacing:6px;font-family:monospace;margin:0 0 24px" code ]);
    login_link =
      (fun to_ ~url ->
        mail to_ ~subject:("Sign in to " ^ site_name) ~heading:("Sign in to " ^ site_name) ~footer:"The link expires shortly. If you did not request it, you can ignore this email."
          [ intro "Open this link and you are signed in. It works once."; button ~url "Sign in" ]) }

let%test "each says whose it is and what to do, as HTML and as a text" =
  let all = default ~from:"Acme <no-reply@acme.test>" () and to_ = Mail.Address.v "ada@x.test" and url = "https://acme.test/v?token=1" in
  List.for_all
    (fun (what, (mail : Mail.t)) ->
      let text = Option.get mail.text in
      Hunt_unit.contains mail.subject "Acme" && Hunt_unit.contains text what && Hunt_unit.contains text "— Acme" && Hunt_unit.contains (Option.get mail.html) what && mail.to_ = [ to_ ])
    [ (url, all.verify_email to_ ~url); (url, all.reset_password to_ ~url); (url, all.enroll_account to_ ~url); (url, all.login_link to_ ~url); ("123456", all.login_code to_ ~code:"123456") ]
