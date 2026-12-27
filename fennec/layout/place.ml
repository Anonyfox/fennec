type t =
  | Made
  | Server
  | On_the_server
  | Migration
  | Seed
  | Shared
  | Component
  | Method
  | Publication
  | Email
  | Page of { app : string; file : string }

let shared = [ "collections"; "lib"; "workflows"; "services"; "migrations"; "web/components"; "web/methods"; "web/publications"; "web/emails" ]
let folders = [ "collections"; "lib"; "workflows"; "services"; "migrations"; "seed"; "web"; "test"; "vendor"; "public"; "private"; "texts" ]

let meant known name = match String.spellcheck ~max_dist:(fun _ -> 1) (fun one -> List.iter one known) name with one :: _ when one <> name -> Some one | _ -> None

let misspelt names =
  List.find_map (fun name -> Option.map (fun one -> Printf.sprintf "%s/: Fennec knows no such folder. Is it %s/?" name one) (if List.mem name folders then None else meant folders name))
    (List.filter (fun name -> name <> "" && name.[0] <> '_' && name.[0] <> '.') names)

let%test "a folder with a letter wrong is told, and one of the author's own is not" =
  misspelt [ "web"; "colections" ] = Some "colections/: Fennec knows no such folder. Is it collections/?" && misspelt [ "privat" ] <> None && misspelt [ "seeds" ] <> None
  && misspelt ([ "docs"; "bin"; "scripts"; "_web"; ".git"; "node_modules"; "dist"; "log"; "data" ] @ folders) = None

let made = [ "shared"; "paths"; "frames"; "styles"; "assets"; "routes"; "console" ]

let of_path = function
  | [ "web"; "apps"; ("routes.ml" | "routes.mli") ] -> Ok Made
  | [ file ] when List.mem (Filename.remove_extension file) made -> Ok Made
  | [ "server.ml" ] -> Ok Server
  | ("workflows" | "services") :: _ -> Ok On_the_server
  | "migrations" :: _ -> Ok Migration
  | "seed" :: _ -> Ok Seed
  | ("collections" | "lib") :: _ -> Ok Shared
  | "web" :: "components" :: _ -> Ok Component
  | "web" :: "methods" :: _ -> Ok Method
  | "web" :: "publications" :: _ -> Ok Publication
  | "web" :: "emails" :: _ -> Ok Email
  | "web" :: "apps" :: app :: (_ :: _ as below) -> Ok (Page { app; file = String.concat "/" below })
  | [ "web"; "apps"; _ ] -> Error "a page belongs to an app, and an app is a folder: web/apps/shop/index.mlx"
  | "web" :: _ ->
    Error
      "in web/ there are apps/ (what has an address), components/ (parts of pages), methods/ (what they do or ask on the server), publications/ (what they \
       watch live) and emails/. Pure functions belong into lib/"
  | folder :: _ :: _ when misspelt [ folder ] <> None -> Error (Option.get (misspelt [ folder ]))
  | _ -> Error "no folder of an app says what this file is. What is stored is in collections/, what is computed in lib/, what is done in workflows/, what is seen in web/"

let%test "a file is what its folder says" =
  let of_path path = of_path (String.split_on_char '/' path) in
  List.for_all
    (fun (path, place) -> of_path path = Ok place)
    [ ("server.ml", Server); ("paths.ml", Made); ("web/apps/routes.ml", Made); ("workflows/billing/ordering.ml", On_the_server); ("migrations/in_cents.ml", Migration); ("seed/demo.ml", Seed); ("lib/money.ml", Shared);
      ("collections/order.ml", Shared); ("web/components/cards/card.mlx", Component); ("web/methods/move_card.ml", Method); ("web/publications/cards_of_board.ml", Publication);
      ("web/emails/welcome_mail.mlx", Email); ("web/apps/shop/products/id_.mlx", Page { app = "shop"; file = "products/id_.mlx" }) ]
  && List.for_all (fun path -> Result.is_error (of_path path)) [ "helpers.ml"; "models/order.ml"; "web/store/store.ml"; "web/apps/index.mlx" ]
