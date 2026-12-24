(* A name in a path reaches whoever reads it as it is meant, also with a slash in it, and a link that is made of it leads back to it. *)

open Paw

let check = Hunt_unit.check
let show = function None -> "none" | Some values -> String.concat ", " (List.map (fun (called, value) -> Printf.sprintf "%s=%S" called value) values)
let read pattern path = Paw_pattern.read (Paw_pattern.of_string pattern) (Paw_path.split (Paw_path.plain path))

let reads pattern path expected =
  Hunt_unit.check_eq (pattern ^ " of " ^ path) ~show ~expected ~got:(read pattern path)

let () =
  reads "/users/:id" "/users/42" (Some [ ("id", "42") ]);
  reads "/users/:id" "/users" None;
  reads "/users/:id" "/users/42/x" None;
  reads "/p/:pack/b/:board" "/p/a%20b/b/%C3%A9" (Some [ ("pack", "a b"); ("board", "\195\169") ]);
  reads "/tags/:tag" "/tags/AC%2FDC" (Some [ ("tag", "AC/DC") ]);
  reads "/tags/:tag" "/tags/%2e%2E%2fetc" (Some [ ("tag", "../etc") ]);
  reads "/tags/:tag" "/tags/%ff" (Some [ ("tag", "\239\191\189") ]);
  reads "/tags/:tag" "/tags/100%25" (Some [ ("tag", "100%") ]);
  reads "/tags/:tag" "/tags/%2561" (Some [ ("tag", "%61") ]);
  reads "/tags/gr\195\188n" "/tags/gr%c3%bcn" (Some []);
  reads "/files/*rest" "/files" (Some [ ("rest", "") ]);
  reads "/files/*rest" "/files/a%20b/c.txt" (Some [ ("rest", "a b/c.txt") ]);
  reads "/files/*rest" "/files/private%2Fx/100%25" (Some [ ("rest", "private%2Fx/100%") ]);
  reads "/*" "/a/b" (Some [ ("*", "a/b") ]);
  reads "/%3Aid" "/7" None;
  reads "/%3Aid" "/:id" (Some []);
  reads "/%2A" "/a" None

let () =
  let fills pattern values expected = Hunt_unit.check_eq pattern ~show:Fun.id ~expected ~got:(Paw_pattern.fill (Paw_pattern.of_string pattern) values) in
  fills "/tags/:tag" [ ("tag", "AC/DC") ] "/tags/AC%2FDC";
  fills "/tags/:tag/x" [ ("tag", "50% off?") ] "/tags/50%25%20off%3F/x";
  fills "/tags/:tag" [ ("tag", "") ] "/tags";
  fills "/files/*rest" [ ("rest", "a b/c") ] "/files/a%20b/c";
  fills "/" [] "/";
  check "a hole without a value"
    (match Paw_pattern.fill (Paw_pattern.of_string "/tags/:tag") [] with _ -> false | exception Invalid_argument why -> Hunt_unit.contains why {|"tag"|});
  check "an address keeps what it means" (Paw_path.address "/gr\195\188n/a b?q=\"x\"&r=%2F#c" = "/gr%C3%BCn/a%20b?q=%22x%22&r=%2F#c" && Paw_path.address "/\\evil\r\nx: y" = "/%5Cevil%0D%0Ax:%20y")

(* whatever the names are, the link that is made of them is read as them, and its path has them *)
let () =
  let signs = [| "a"; "/"; "%"; "."; ":"; "*"; "?"; "#"; " "; "2F"; "\195\188"; "\\"; "+"; ";" |] in
  let name () =
    let rec one () = match String.concat "" (List.init (1 + Random.int 5) (fun _ -> signs.(Random.int (Array.length signs)))) with name when Paw_path.is_name name -> name | _ -> one () in
    one ()
  in
  for _ = 1 to 20_000 do
    let tag = name () and page = name () and rest = List.init (Random.int 4) (fun _ -> name ()) in
    let whole = List.filter Paw_path.is_name (List.concat_map (String.split_on_char '/') rest) in
    let values = [ ("tag", tag); ("page", page); ("rest", String.concat "/" rest) ] in
    let path = Paw_pattern.fill (Paw_pattern.of_string "/t/:tag/:page/*rest") values in
    check path (Paw_path.plain path = path && read "/t/:tag/:page/*rest" path = Some [ ("tag", tag); ("page", page); ("rest", String.concat "/" whole) ]);
    check "its names" (Paw_path.names path = "t" :: tag :: page :: whole)
  done

(* ──── at a server ──── *)

let answer endpoint path = (Paw.run (Endpoint.handler endpoint) (Http.make_request ~meth:GET ~path ())).body

let () =
  let app =
    endpoint ~name:"app" ()
    |> use (under [ "/files/private" ] (fun c -> Conn.text ~status:403 c "no"))
    |> get "/tags/:tag" (fun c -> Conn.text c (segment c "tag"))
    |> get "/files/*rest" (fun c -> Conn.text c (segment c "rest"))
    |> use (Route.get "/paw/:tag" (fun c -> Conn.text c (segment c "tag")))
    |> get "/names/*" (fun c -> Conn.text c (String.concat "|" (Conn.path_names c)))
  in
  let says path expected = Hunt_unit.check_eq path ~show:Fun.id ~expected ~got:(answer app path) in
  says "/tags/gr%C3%BCn" "gr\195\188n";
  says "/tags/AC%2FDC" "AC/DC";
  says "/paw/AC%2FDC" "AC/DC";
  says "/names/AC%2FDC/%C3%BC" "names|AC/DC|\195\188";
  says "/files/private/x" "no";
  (* it is not below the guarded path, and does not look so either *)
  says "/files/private%2Fx" "private%2Fx";
  let to_ address = Conn.resp (Conn.redirect (Conn.make (Http.make_request ~meth:GET ~path:"/" ())) address) in
  check "a redirect has letters that every client can read"
    (match to_ "/tags/gr\195\188n" with Some { headers; _ } -> List.assoc_opt "location" headers = Some "/tags/gr%C3%BCn" | None -> false);
  print_endline "a name in a path is what it means, and so is a link to it"
