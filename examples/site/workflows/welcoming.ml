(* The first mail that somebody gets. *)
let welcome ~name ~address =
  let open Fennec.Mail in
  let html = Fur_email.to_email (Welcome_mail.make ~name ~url:(Paw.Url.absolute "/confirm") () ()) in
  ignore
    (send
       (make ~from:(Address.v ~name:"Fennec" "no-reply@fennec.dev") ~to_:[ Address.v ~name address ] ~subject:"Welcome to Fennec"
          ~text:"Welcome aboard — confirm your email to get started." ~html ()))
