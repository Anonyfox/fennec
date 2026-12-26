(* See favicon.mli. The set is data; generation is a fold over it through {!Engine.process}. *)

type icon = {
  filename : string;
  size : int;
  format : Format.t;
}

let set =
  [ { filename = "favicon.ico"; size = 32; format = Format.Ico };
    { filename = "apple-touch-icon.png"; size = 180; format = Format.Png };
    { filename = "icon-192.png"; size = 192; format = Format.Png };
    { filename = "icon-512.png"; size = 512; format = Format.Png } ]

let html_snippet =
  String.concat "\n"
    [ {|<link rel="icon" href="/favicon.ico" sizes="any">|};
      {|<link rel="apple-touch-icon" href="/apple-touch-icon.png">|};
      {|<link rel="manifest" href="/manifest.webmanifest">|} ]

let manifest_json =
  {|{
  "icons": [
    { "src": "/icon-192.png", "sizes": "192x192", "type": "image/png" },
    { "src": "/icon-512.png", "sizes": "512x512", "type": "image/png", "purpose": "any maskable" }
  ]
}
|}

let generate ~input ~dir =
  let ( let* ) = Result.bind in
  (* each icon is a centre-cropped square at its size *)
  let one (i : icon) =
    let op = { Op.default with resize = Some (Geometry.Box (i.size, i.size)); fit = Op.Cover } in
    let* bytes = Engine.process ~input ~format:i.format ~op in
    Engine.write_file (Filename.concat dir i.filename) bytes
  in
  let rec all = function
    | [] -> Ok ()
    | i :: rest ->
      let* () = one i in
      all rest
  in
  let* () = all set in
  let* () = Engine.write_file (Filename.concat dir "manifest.webmanifest") (Bytes.of_string manifest_json) in
  Ok html_snippet

let%test_unit "every icon of the set is written, with the manifest, and the page is told of them [budget 400ms: draws all four]" =
  Hunt_unit.with_files [ ("logo.svg", {|<svg xmlns="http://www.w3.org/2000/svg" width="8" height="8"><rect width="8" height="8"/></svg>|}) ] @@ fun dir ->
  let read name = In_channel.with_open_bin (Filename.concat dir name) In_channel.input_all in
  let page = Result.get_ok (generate ~input:(Bytes.of_string (read "logo.svg")) ~dir) in
  Hunt_unit.check "the page" (page = html_snippet && Hunt_unit.contains page "manifest.webmanifest");
  List.iter (fun (i : icon) -> Hunt_unit.check i.filename (String.length (read i.filename) > 0)) set;
  Hunt_unit.check "the manifest" (read "manifest.webmanifest" = manifest_json);
  Hunt_unit.check "an .ico is one" (String.starts_with ~prefix:"\000\000\001\000" (read "favicon.ico"))
