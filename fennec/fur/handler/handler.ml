type 'p outcome = Render of 'p | Html of 'p | Json of string | Text of string | Redirect of string | Not_found | Error of int

let render p = Render p
let html p = Html p
let json codec value = Json (Sift.encode_json codec value)
let text s = Text s
let redirect url = Redirect url
let not_found = Not_found
let error status = Error status
let guard conn ~user ~login f = match user conn with Some id -> f id | None -> Redirect login

module Server_only = struct
  type 'a t = Hold of 'a

  let wrap x = Hold x
  let get (Hold x) = x
end

let root = "fur-page"
let bundle name = "/_handlers/" ^ name ^ "/main.js"
let key name = "handler:" ^ name
let send codec ~name value = Fur.Data.put_seed (key name) (Sift.encode_json codec value)

let payload codec ~name =
  match Option.map (Sift.decode_json codec) (Hashtbl.find_opt (Fur.Data.seed_table ()) (key name)) with
  | Some (Ok value) -> value
  | Some (Error _) -> failwith ("the payload of the page " ^ name ^ " does not fit its codec")
  | None -> failwith ("the page " ^ name ^ " came without its payload")

(* ---- tests ---- *)

type greeting = { who : string; count : int }

let greeting =
  Sift.(seal (record (fun who count -> { who; count }) |> field (req "who" string) (fun g -> g.who) |> field (req "count" int) (fun g -> g.count)))

let ada = { who = "Ada"; count = 3 }

let%test "a payload arrives as it was sent, under the name of its page" =
  Fur.Data.with_context @@ fun () ->
  send greeting ~name:"greet" ada;
  payload greeting ~name:"greet" = ada && (match payload greeting ~name:"me" with _ -> false | exception Failure _ -> true)

let%test "JSON is written with the codec" = json greeting ada = Json {|{"who":"Ada","count":3}|}
let%test "what only the server may know is there for it" = Server_only.get (Server_only.wrap "sk-secret") = "sk-secret"

let%test "guard asks who it is, and sends somebody unknown to sign in" =
  let ask user = guard () ~user ~login:"/login" render in
  ask (fun () -> Some "u123") = Render "u123" && ask (fun () -> None) = Redirect "/login"
