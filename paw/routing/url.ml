(* The app's absolute URLs per endpoint — see url.mli for the resolution order. One immutable table,
   swapped in once at boot; every lookup is an Atomic read plus an assoc over a handful of names. *)

let table : (string * string) list Atomic.t = Atomic.make []

let register bases = Atomic.set table bases

let trim_slash s =
  let n = String.length s in
  if n > 0 && s.[n - 1] = '/' then String.sub s 0 (n - 1) else s

let env name = match Sys.getenv_opt name with Some v when String.trim v <> "" -> Some (trim_slash (String.trim v)) | _ -> None

let env_name endpoint =
  "FENNEC_URL_" ^ String.map (function '-' -> '_' | c -> Char.uppercase_ascii c) endpoint

let base ?endpoint () =
  let bases = Atomic.get table in
  let primary = match bases with (n, _) :: _ -> Some n | [] -> None in
  let name = match endpoint with Some n -> Some n | None -> primary in
  let ( |? ) a f = match a with Some _ -> a | None -> f () in
  (match name with Some n -> env (env_name n) | None -> None)
  |? (fun () -> if name = primary || name = None then env "FENNEC_URL" else None)
  |? (fun () -> Option.bind name (fun n -> Option.map trim_slash (List.assoc_opt n bases)))
  |? (fun () -> env "FENNEC_URL")
  |> Option.value ~default:"http://localhost"

let absolute ?endpoint path =
  let path = if path = "" || path.[0] = '/' then path else "/" ^ path in
  base ?endpoint () ^ Paw_path.address path

(* ──── tests ──── *)

let with_env vars f =
  let saved = List.map (fun (k, _) -> (k, Sys.getenv_opt k)) vars in
  List.iter (fun (k, v) -> Unix.putenv k v) vars;
  let saved_table = Atomic.get table in
  Fun.protect f ~finally:(fun () ->
      Atomic.set table saved_table;
      List.iter (fun (k, v) -> Unix.putenv k (Option.value v ~default:"")) saved)

let%test "registered bases resolve per endpoint; the primary is the default" =
  with_env [ ("FENNEC_URL", ""); ("FENNEC_URL_WEB", ""); ("FENNEC_URL_ADMIN", "") ] @@ fun () ->
  register [ ("web", "http://localhost:9134"); ("admin", "http://localhost:9135/") ];
  absolute "/orders/1" = "http://localhost:9134/orders/1"
  && absolute "/tags/gr\195\188n?q=a b" = "http://localhost:9134/tags/gr%C3%BCn?q=a%20b"
  && absolute ~endpoint:"admin" "stock" = "http://localhost:9135/stock"
  && base ~endpoint:"nope" () = "http://localhost"

let%test "FENNEC_URL_<NAME> wins; FENNEC_URL speaks for the primary only" =
  with_env [ ("FENNEC_URL", "https://shop.example/"); ("FENNEC_URL_BACK_ROOM", "https://admin.example"); ("FENNEC_URL_WEB", "") ]
  @@ fun () ->
  register [ ("web", "http://localhost:9134"); ("back-room", "http://localhost:9135"); ("api", "http://localhost:9136") ];
  base () = "https://shop.example"
  && base ~endpoint:"back-room" () = "https://admin.example"
  && base ~endpoint:"api" () = "http://localhost:9136"
