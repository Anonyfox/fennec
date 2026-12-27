(* See contract.mli. The post-release human report + Dockerfile. Pure string-building (primitive args,
   not the pipeline's record types) so it is decoupled and unit-testable. *)

let human_size bytes =
  let b = float_of_int bytes in
  if bytes >= 1024 * 1024 then Printf.sprintf "%.1f MB" (b /. 1024. /. 1024.)
  else if bytes >= 1024 then Printf.sprintf "%.1f KB" (b /. 1024.)
  else Printf.sprintf "%d B" bytes

let%test "human_size renders MB" = human_size (44 * 1024 * 1024) = "44.0 MB"
let%test "human_size renders KB" = human_size 9728 = "9.5 KB"
let%test "human_size renders bytes" = human_size 512 = "512 B"

let render ~path ~bytes ~embedded ~settings =
  let assets_line =
    match embedded with
    | Some n -> Printf.sprintf "assets embedded: %d file%s" n (if n = 1 then "" else "s")
    | None -> "no web root (API/SSR-only)"
  in
  let buf = Buffer.create 512 in
  let p fmt = Printf.ksprintf (Buffer.add_string buf) fmt in
  p "\n  released  %s  (%s · native · production · prod-lean · %s)\n\n" path (human_size bytes) assets_line;
  p "  run it (it is production by default — no mode flag needed):\n";
  p "    MONGO_URL=<url> %s\n\n" path;
  p "  what it reads from its environment, as `%s settings` says it:\n\n%s" path settings;
  Buffer.contents buf

let%test "the run line needs no mode flag — production by default" =
  let s = render ~path:"./dist/server" ~bytes:1000 ~embedded:(Some 3) ~settings:"" in
  (not (Hunt_unit.contains s "FENNEC_ENV=production"))
  && Hunt_unit.contains s "MONGO_URL=<url> ./dist/server"

let%test "the contract has what the server says about its settings" =
  Hunt_unit.contains (render ~path:"p" ~bytes:1 ~embedded:None ~settings:"  STRIPE_KEY  secret, is not set\n") "STRIPE_KEY  secret"

let%test "the embed count is pluralised, API-only is labelled" =
  Hunt_unit.contains (render ~path:"p" ~bytes:1 ~embedded:(Some 1) ~settings:"") "1 file)"
  && Hunt_unit.contains (render ~path:"p" ~bytes:1 ~embedded:None ~settings:"") "API/SSR-only"

(* Both images are this one: the program and nothing beside it, for a user who may do nothing else, with folders where data can stay. There is no shell in it and no
   package that could be out of date. Whoever calls others with https needs to know whom to trust, so that list is there. *)
let runtime ~from ~name =
  Printf.sprintf
    {|FROM debian:stable-slim AS around
RUN apt-get update && apt-get install -y --no-install-recommends ca-certificates && mkdir -p /around/data /around/tmp && chmod 1777 /around/tmp

FROM scratch AS runtime
COPY --from=around /etc/ssl/certs/ca-certificates.crt /etc/ssl/certs/ca-certificates.crt
COPY --from=around --chown=10001:10001 /around/ /
COPY %s /app/%s

# It listens at every address of the container: docker run -p 80:8080. With ~acme it has https there, and plain HTTP beside it:
# docker run -p 443:8080 -p 80:8081 -v shop:/data -e FENNEC_ACME_DIR=/data/certificates
ENV FENNEC_PORT=8080 FENNEC_HTTP_PORT=8081
EXPOSE 8080

# What it writes is in /data, or gone with the container. An app that keeps data wants to be told where, and does not start without:
# docker run -v shop:/data -e MONGO_URL=burrow:///data/db, or -e MONGO_URL=mongodb://… for a server.
# /tmp is a volume too, so that it runs with --read-only.
VOLUME ["/data", "/tmp"]
USER 10001:10001
CMD ["/app/%s"]
|}
    from name name

let%test "an image has a user without rights, folders that stay, whom to trust, and nothing that would have to be said again" =
  let d = runtime ~from:"dist/shop" ~name:"shop" in
  List.for_all (Hunt_unit.contains d) [ "FROM scratch AS runtime"; "COPY dist/shop /app/shop\n"; "USER 10001:10001\n"; {|VOLUME ["/data", "/tmp"]|}; {|CMD ["/app/shop"]|}; "--chown=10001:10001 /around/ /\n"; "/etc/ssl/certs/ca-certificates.crt\n" ]
  && not (Hunt_unit.contains d "FENNEC_ENV")

let dockerfile ~name ~bin =
  (* what is copied is told from the folder of the project *)
  let bin = if String.starts_with ~prefix:"./" bin then String.sub bin 2 (String.length bin - 2) else bin in
  Printf.sprintf
    {|# Written by `fennec release --docker`: an image with the program that it has built, which has to be one for Linux. On a Mac
# `fennec release --target linux/amd64 --image shop:1` builds both inside of Docker.
%s|}
    (runtime ~from:bin ~name)

let%test "the program lies in the folder of the project" = Hunt_unit.contains (dockerfile ~name:"server" ~bin:"./dist/server") "COPY dist/server /app/server"
