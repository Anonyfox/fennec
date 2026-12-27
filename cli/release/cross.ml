(* See cross.mli. *)

type platform = {
  os : string;
  arch : string;
}

let slug p = p.os ^ "-" ^ p.arch
let docker_platform p = p.os ^ "/" ^ p.arch

let%test "slug + docker_platform forms" =
  let p = { os = "linux"; arch = "amd64" } in
  slug p = "linux-amd64" && docker_platform p = "linux/amd64"

type output =
  | To_dir of string
  | To_image of string
  | What_it_says of string

let default_base = "ocaml/opam:debian-13-ocaml-5.4"

(* ── target parsing ─────────────────────────────────────────────────────────────────────────────── *)

let supported_arches = [ "amd64"; "arm64" ]

let parse_one (raw : string) : (platform, string) result =
  let s = String.trim raw in
  match String.split_on_char '/' s with
  | [ os; arch ] -> (
    let os = String.lowercase_ascii os and arch = String.lowercase_ascii arch in
    match os with
    | "darwin" | "macos" ->
      Error
        (Printf.sprintf
           "target %S: Docker cannot build macOS binaries (there are no macOS containers). Build on a \
            Mac (`fennec release` already makes the host's macOS binary), or use a macOS CI runner — see \
            README.md."
           s)
    | "windows" ->
      Error (Printf.sprintf "target %S: Docker cannot build Windows binaries here — use a Windows CI runner (see README.md)." s)
    | "linux" ->
      if List.mem arch supported_arches then Ok { os; arch }
      else Error (Printf.sprintf "target %S: unsupported arch %S (supported: %s)." s arch (String.concat ", " supported_arches))
    | _ -> Error (Printf.sprintf "target %S: only linux/<arch> is buildable via Docker." s))
  | _ -> Error (Printf.sprintf "target %S: expected the form os/arch, e.g. linux/amd64." s)

let parse_targets (specs : string list) : (platform list, string) result =
  let raw = List.concat_map (String.split_on_char ',') specs |> List.map String.trim |> List.filter (fun s -> s <> "") in
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | s :: rest -> ( match parse_one s with Error _ as e -> e | Ok p -> if List.mem p acc then go acc rest else go (p :: acc) rest)
  in
  go [] raw

let%test "parse linux/amd64" = parse_targets [ "linux/amd64" ] = Ok [ { os = "linux"; arch = "amd64" } ]

let%test "comma-separated parses + dedups, order preserved" =
  parse_targets [ "linux/amd64,linux/arm64,linux/amd64" ] = Ok [ { os = "linux"; arch = "amd64" }; { os = "linux"; arch = "arm64" } ]

let%test "darwin is rejected with macOS guidance" =
  match parse_targets [ "darwin/arm64" ] with Error m -> Hunt_unit.contains m "macOS" | Ok _ -> false

let%test "windows is rejected" = (match parse_targets [ "windows/amd64" ] with Error _ -> true | Ok _ -> false)

let%test "an unsupported arch is rejected, naming the supported set" =
  match parse_targets [ "linux/riscv64" ] with Error m -> Hunt_unit.contains m "arch" | Ok _ -> false

let%test "a malformed target is rejected" = (match parse_targets [ "linux" ] with Error _ -> true | Ok _ -> false)

let docker_available () : (unit, string) result =
  if Sys.command "docker buildx version >/dev/null 2>&1" = 0 then Ok ()
  else
    Error
      "docker (with buildx) is required for --target cross-builds. Install Docker Desktop (or the docker \
       buildx plugin) and retry; or run `fennec release` without --target to build for this host."

(* ── the generated Dockerfile ───────────────────────────────────────────────────────────────────── *)

let stage = function To_dir _ -> "file" | To_image _ -> "runtime" | What_it_says _ -> "says"
let words = [ "collections"; "settings" ]

(* All three results are in it, so whatever is asked for second is there already. *)
let build_dockerfile ~base ~folder ~name =
  let app = if folder = "." then "/home/opam/app" else "/home/opam/app/" ^ folder in
  let built = app ^ "/dist/" ^ name in
  (* [settings] ends with 1 where one is missing, and here all are *)
  let ask word = Printf.sprintf "(env -i dist/%s %s > /home/opam/says/%s || true)" name word word in
  Printf.sprintf
    {|# syntax=docker/dockerfile:1
# Written by `fennec release --target …`: the app is built in a container of the platform that it is for, by `fennec release` there, with all that it checks.
# The first time the packages are compiled, which takes minutes. Docker keeps them until the app asks for others.
FROM %s AS build
# only what says which packages they are: a change of the app compiles none of them again. What these need of the system opam installs with them,
# but for the one library that only a program with everything in it needs
WORKDIR /home/opam/packages
COPY --chown=opam:opam .fennec/release/packages/*.opam ./
RUN sudo apt-get update -qq && sudo apt-get install -qq -y libzstd-dev && opam update --yes && opam install . --deps-only --yes
WORKDIR /home/opam/app
COPY --chown=opam:opam . .
WORKDIR %s
RUN opam exec -- fennec release
RUN mkdir -p /home/opam/says && %s

FROM scratch AS file
COPY --from=build %s /%s

FROM scratch AS says
COPY --from=build /home/opam/says /

%s|}
    base app (String.concat " && " (List.map ask words)) built name (Contract.runtime ~from:("--from=build " ^ built) ~name)

let%test "it is built and checked by `fennec release` in the folder of the app, and each result is a stage of its own" =
  let d = build_dockerfile ~base:default_base ~folder:"apps/shop" ~name:"server" in
  List.for_all (Hunt_unit.contains d)
    [ "WORKDIR /home/opam/app/apps/shop\nRUN opam exec -- fennec release\n"; "(env -i dist/server settings > /home/opam/says/settings || true)"; "FROM scratch AS file\nCOPY --from=build /home/opam/app/apps/shop/dist/server /server\n";
      "COPY --from=build /home/opam/app/apps/shop/dist/server /app/server\n" ]
  && Hunt_unit.contains (build_dockerfile ~base:default_base ~folder:"." ~name:"server") "WORKDIR /home/opam/app\nRUN opam exec"

(* ── the buildx command ─────────────────────────────────────────────────────────────────────────── *)

let buildx_command ~platform ~dockerfile ~context ~output =
  let result =
    match output with
    | To_dir dir | What_it_says dir -> Printf.sprintf "--output type=local,dest=%s" (Filename.quote dir)
    | To_image tag -> Printf.sprintf "--tag %s --load" (Filename.quote tag)
  in
  Printf.sprintf "docker buildx build --platform %s -f %s --target %s %s %s" (docker_platform platform) (Filename.quote dockerfile) (stage output) result (Filename.quote context)

let%test "each result has its stage and its way out" =
  let asked output = buildx_command ~platform:{ os = "linux"; arch = "arm64" } ~dockerfile:"/tmp/D" ~context:"." ~output in
  asked (To_dir "dist/x") = "docker buildx build --platform linux/arm64 -f '/tmp/D' --target file --output type=local,dest='dist/x' '.'"
  && asked (To_image "app:1") = "docker buildx build --platform linux/arm64 -f '/tmp/D' --target runtime --tag 'app:1' --load '.'"
  && Hunt_unit.contains (asked (What_it_says "s")) "--target says --output type=local,dest='s'"
