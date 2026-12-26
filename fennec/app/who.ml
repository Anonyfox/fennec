module Accounts = Fennec_accounts.Accounts

let public () = ()
let signed_in () = Accounts.signed_in ()

let only ?(why = "You may not open this.") holds () =
  let user = signed_in () in
  if holds user then user else raise (Fur.Forbidden why)

let may ?why permission = only ?why (fun user -> Accounts.permits user permission)
let in_role ?why role = only ?why (fun _ -> Accounts.in_role role)

type actions = Paw.Conn.t -> (string * (unit -> Fennec_web.Form.outcome)) list
type t = { ask : (Paw.Conn.t -> unit) option; alone : bool; shows : bool; takes : int option; does : actions option; above : t list }

let anybody = { ask = None; alone = false; shows = false; takes = None; does = None; above = [] }
let asks ask = { anybody with ask = Some ask }
let opened t = { t with alone = true }
let shows t = { t with shows = t.ask <> None }
let takes sizes t = { t with takes = Some (List.fold_left max 0 sizes) }
let does actions t = { t with does = Some actions }
let actions t = t.does
let body t = Option.map (fun bytes -> `Whole bytes) t.takes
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

let by_visitor conn =
  match Accounts.me ~conn () with
  | Some user -> "user " ^ user
  | None -> ( match Paw.Conn.remote_ip conn with Some ip -> Paw.Ip.counts_as ip | None -> "")

(* a program is who its key says. Only where the key was looked at: what nobody checks would be another visitor each time *)
let by_key_of who conn =
  match Paw.Conn.req_header conn "authorization" with
  | Some key when who.ask <> None && Accounts.me ~conn () = None -> "key " ^ Digest.string key
  | _ -> by_visitor conn

let counted key ~burst ~per_second =
  let deny wait _ = raise (Fennec_fur_handler.Refusal.Refused { status = 429; headers = [ ("retry-after", string_of_int wait) ]; why = "Slow down — try again in a moment" }) in
  let count = Paw.Rate_limit.make ~key ~capacity:burst ~per_second ~deny () in
  fun conn act -> ignore (count conn); act ()

let limit ~burst ~per_second = counted by_visitor ~burst ~per_second
let limit_of who ~burst ~per_second = counted (by_key_of who) ~burst ~per_second

let%test "a limit counts for each visitor, and says no in words" =
  let limited = limit ~burst:2 ~per_second:0. in
  let no f = match f () with () -> "" | exception Fennec_fur_handler.Refusal.Refused { status = 429; headers = [ ("retry-after", _) ]; why } -> why in
  let from ip = no (fun () -> limited (Paw.Conn.make (Paw.Http.make_request ~meth:POST ~path:"/" ~remote_ip:(Some ip) ())) Fun.id) in
  let first = from "10.0.0.1" in
  let second = from "10.0.0.1" in
  let third = from "10.0.0.1" in
  let other = from "10.0.0.2" in
  [ first; second; third; other ] = [ ""; ""; "Slow down — try again in a moment"; "" ]

let%test "a program is counted by its key where that was looked at, and else as everybody" =
  let from who =
    let limited = limit_of who ~burst:1 ~per_second:0. in
    fun key -> match limited (Paw.Conn.make (Paw.Http.make_request ~meth:POST ~path:"/" ~headers:[ ("authorization", key) ] ~remote_ip:(Some "10.0.0.1") ())) Fun.id with () -> true | exception _ -> false
  in
  let closed = from (asks ignore) and opened = from anybody in
  let first = closed "a" in let again = closed "a" in let another = closed "b" in
  let guest = opened "a" in let same = opened "b" in
  [ first; again; another; guest; same ] = [ true; false; true; true; false ]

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
