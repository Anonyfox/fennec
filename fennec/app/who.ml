module Accounts = Fennec_accounts.Accounts

let public () = ()
let signed_in () = Accounts.signed_in ()

let only ?(why = "You may not open this.") holds () =
  let user = signed_in () in
  if holds user then user else raise (Fur.Forbidden why)

let may ?why permission = only ?why (fun user -> Accounts.permits user permission)
let in_role ?why role = only ?why (fun _ -> Accounts.in_role role)

type t = { ask : (Paw.Conn.t -> unit) option; alone : bool; shows : bool; above : t list }

let anybody = { ask = None; alone = false; shows = false; above = [] }
let asks ask = { anybody with ask = Some ask }
let opened t = { t with alone = true }
let shows t = { t with shows = t.ask <> None }
let below above t = { t with above }
let lacks_a_proof ~layout page = page.alone && List.exists (fun t -> t.shows) (layout :: page.above)
let is_closed t = t.ask <> None

let once ask =
  let proof = Paw.Assigns.key "access" in
  fun conn ->
    match Paw.Conn.get conn proof with
    | Some proved -> proved
    | None ->
      let proved = Paw.Conn.with_current conn (fun () -> ask conn) in
      ignore (Paw.Conn.assign conn proof proved);
      proved

let given _ view = view

let drawn view =
  match Paw.Conn.current () with
  | Some conn -> view conn
  | None -> invalid_arg "this page shows what `access` has proved, and there is no request here that it could be asked for. In a test, call its `view` with it"

let before t serve =
  match t.ask with
  | None -> serve
  | Some ask ->
    fun conn ->
      Paw.Conn.with_current conn (fun () -> ask conn);
      serve conn

let further_in page serve = if page.alone then serve else List.fold_right before page.above serve

let inside ~layout ~login page serve =
  let serve = if page.alone then serve else before layout serve in
  match login with
  | None -> serve
  | Some login ->
    let sign_in = Accounts.require_user ~redirect:login () in
    fun conn -> ( try serve conn with Fur.Forbidden _ when Accounts.me ~conn () = None -> sign_in conn)

let%fixture answer ?(layout = anybody) ?login page =
  match inside ~layout ~login page (further_in page @@ before page (fun conn -> Paw.Conn.text conn "here")) (Paw.Conn.make (Paw.Http.make_request ~meth:GET ~path:"/desk" ~query_string:"n=1" ())) with
  | conn -> (
    match Paw.Conn.resp conn with
    | Some { status = 302; headers; _ } -> "to " ^ List.assoc "Location" (List.map (fun (k, v) -> (String.capitalize_ascii k, v)) headers)
    | Some answer -> answer.body
    | None -> "nothing")
  | exception Fur.Forbidden why -> why
  | exception Fur.Missing -> "missing"

let%fixture closed () = asks (fun _ -> ignore (signed_in ()))
let%fixture hidden () = asks (fun _ -> raise Fur.Missing)

let%test "what a layout closes is closed below, unless the page says that it is open" =
  answer anybody = "here" && answer ~layout:(closed ()) anybody = "Sign in first" && answer ~layout:(closed ()) (opened anybody) = "here"
  && answer ~layout:(closed ()) (opened (hidden ())) = "missing"

let%test "the layout is asked first, and then the page too" =
  answer ~layout:(closed ()) (hidden ()) = "Sign in first" && answer ~layout:(hidden ()) (closed ()) = "missing" && answer ~layout:(asks ignore) (closed ()) = "Sign in first"

let%test "the layouts further in are asked from the outside in, and an open page asks none of them" =
  let asked = ref [] in
  let says name = asks (fun _ -> asked := name :: !asked) in
  let order page = asked := []; ignore (answer ~layout:(says "app") page); List.rev !asked in
  let page = below [ says "pack"; says "settings" ] (says "page") in
  order page = [ "app"; "pack"; "settings"; "page" ] && order (opened page) = [ "page" ]
  && lacks_a_proof ~layout:anybody (opened (below [ shows (closed ()) ] anybody)) && not (lacks_a_proof ~layout:(shows anybody) (opened page))

let%test "what is asked twice for one request is proved once, and again for the next" =
  let asked = ref 0 in
  let proved = once (fun conn -> incr asked; (!asked, Option.fold ~none:false ~some:(( == ) conn) (Paw.Conn.current ()))) in
  let conn () = Paw.Conn.make (Paw.Http.make_request ~meth:GET ~path:"/" ()) in
  let one = conn () in
  let first = proved one in
  first = (1, true) && proved one = first && Paw.Conn.with_current one (fun () -> drawn proved) = first && proved (conn ()) = (2, true)

let%test "a guest is sent to sign in and comes back; what is not there is not there for a guest either" =
  answer ~login:"/login" (closed ()) = "to /login?next=%2Fdesk%3Fn%3D1" && answer ~layout:(closed ()) ~login:"/login" anybody = "to /login?next=%2Fdesk%3Fn%3D1"
  && answer ~login:"/login" (hidden ()) = "missing"
