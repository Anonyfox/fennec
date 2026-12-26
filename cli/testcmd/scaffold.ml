(* `fennec test new <cut> <name>`: the first file of a suite. What makes a program of all of them is in the app's .fennec/app.dune. *)

let cuts = [ "http"; "browser"; "system" ]

(* a starter suite that compiles and passes against the example-style app. *)
let starter_template cut name =
  match cut with
  | "http" ->
    Printf.sprintf
      {|(* An Http suite — assert on responses, no browser. Drop more `let%%http` blocks here, or more
   `*_test.ml` files in this directory. No ~url: `fennec test http` boots an isolated instance per
   suite and hands it over. *)
open Hunt.Http

let%%http %S = fun () ->
  check "home page responds" (fun () -> get "/" ~expect:[ status 200 ])
|}
      name
  | "browser" ->
    Printf.sprintf
      {|(* A Browser suite — drive a real headless Chrome over CDP. Each test gets a fresh page. Drop
   more `let%%browser` blocks here, or more `*_test.ml` files in this directory. *)
open Hunt.Browser

let%%browser %S = fun page ->
  page |> goto "/" |> expect_visible "body" |> ignore
|}
      name
  | "system" ->
    Printf.sprintf
      {|(* A System suite — drives the real `fennec dev` and asserts its observable behaviour. The
   sandbox reaps the whole process group on teardown (no orphans); waits are deadline-bounded. *)
open Hunt.System
module E2e = Fennec_e2e.Make (Hunt)

let%%system %S = fun sb ->
  let dev = E2e.dev sb in
  E2e.ready dev;
  check "the dev gateway is serving" (port_open 4000)
|}
      name
  | _ -> ""

let%test "starter uses the right ppx + the given name" =
  Hunt_unit.contains (starter_template "http" "checkout") "let%http \"checkout\""
  && Hunt_unit.contains (starter_template "system" "boots") "let%system \"boots\""

(* validate the request, purely: a known cut + a non-empty, identifier-safe name. *)
let validate ~cut ~name : (unit, string) result =
  if not (List.mem cut cuts) then
    Error (Printf.sprintf "unknown cut %S — expected one of: %s" cut (String.concat ", " cuts))
  else if name = "" then Error "a suite name is required: fennec test new <cut> <name>"
  else if not (String.for_all (fun c -> (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '_') name) then
    Error (Printf.sprintf "suite name %S must be a lowercase identifier (a-z, 0-9, _)" name)
  else Ok ()

let%test "validate: good" = validate ~cut:"http" ~name:"checkout" = Ok ()

let%test "validate: unknown cut names the set" =
  match validate ~cut:"bogus" ~name:"x" with Error m -> Hunt_unit.contains m "http, browser, system" | Ok () -> false

let%test "validate: empty name rejected" = (match validate ~cut:"http" ~name:"" with Error _ -> true | Ok () -> false)
let%test "validate: bad chars rejected" = (match validate ~cut:"http" ~name:"Check-Out" with Error _ -> true | Ok () -> false)

let create ~app ~cut ~name =
  Result.bind (validate ~cut ~name) @@ fun () ->
  let file = Printf.sprintf "test/%s/%s_test.ml" cut name in
  let path = Filename.concat app file in
  if Sys.file_exists path then Error (file ^ " already exists")
  else begin
    Fennec_dev.Scaffold.write_file path (starter_template cut name);
    Ok file
  end

let%test "one file, and never over another" =
  Hunt_unit.with_files [] @@ fun app ->
  let create () = create ~app ~cut:"http" ~name:"checkout" in
  create () = Ok "test/http/checkout_test.ml" && Result.is_error (create ())
