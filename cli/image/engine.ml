(* See engine.mli. The typed wrapper over the native FFI, plus the file I/O the CLI needs. The native
   call raises [Failure] on error (the buildkit seam); we turn that into a [result] here so the rest of
   the library and the CLI stay exception-free. *)

let process ~input ~format ~op =
  try Ok (Fennec_buildkit.Image.process ~input ~format:(Format.to_engine format) ~opts:(Op.to_opts op))
  with Failure m -> Error m

let read_file path =
  try Ok (In_channel.with_open_bin path (fun ic -> Bytes.of_string (In_channel.input_all ic)))
  with Sys_error m -> Error m

let rec mkdir_p dir =
  if dir = "" || dir = "." || dir = "/" || Sys.file_exists dir then ()
  else begin
    mkdir_p (Filename.dirname dir);
    (try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())
  end

let write_file path bytes =
  try
    mkdir_p (Filename.dirname path);
    Out_channel.with_open_bin path (fun oc -> Out_channel.output_bytes oc bytes);
    Ok ()
  with
  | Sys_error m -> Error m
  | Unix.Unix_error (e, _, _) -> Error (Unix.error_message e)

let process_file ~input ~output ~format ~op =
  Result.bind (read_file input) (fun bytes ->
      Result.bind (process ~input:bytes ~format ~op) (fun out -> write_file output out))

(* a 2x2 24-bit BMP: a real picture that needs no codec and no checksum to be written *)
let%fixture two_by_two () =
  let b = Buffer.create 70 in
  Buffer.add_string b "BM";
  List.iter (fun n -> Buffer.add_int32_le b (Int32.of_int n)) [ 70; 0; 54; 40; 2; 2 ];
  List.iter (Buffer.add_uint16_le b) [ 1; 24 ];
  List.iter (fun n -> Buffer.add_int32_le b (Int32.of_int n)) [ 0; 16; 2835; 2835; 0; 0 ];
  Buffer.add_string b "\255\000\000\000\255\000\000\000\000\000\255\255\255\255\000\000";
  Buffer.to_bytes b

let%fixture sized ?(fit = Op.Contain) resize = { Op.default with resize = Some resize; fit }
let%fixture made input format op = Result.fold ~ok:Bytes.to_string ~error:failwith (process ~input ~format ~op)

let%test_unit "a picture in each format, told by its first bytes" =
  let is what prefix format op = Hunt_unit.check what (String.starts_with ~prefix (made (two_by_two ()) format op)) in
  let square n = sized ~fit:Op.Cover (Geometry.Box (n, n)) in
  is "PNG" "\137PNG\r\n\026\n" Format.Png (square 8);
  is "JPEG" "\255\216" Format.Jpeg { Op.default with quality = Some 70 };
  is "GIF" "GIF8" Format.Gif Op.default;
  is "WebP" "RIFF" Format.Webp (square 4);
  Hunt_unit.check "of its own kind of RIFF" (Hunt_unit.contains (made (two_by_two ()) Format.Webp (sized (Geometry.Width 32))) "WEBP");
  is "ICO" "\000\000\001\000" Format.Ico (square 16)

(* the width and the height stand in a PNG's first chunk *)
let%fixture png_size png = (Int32.to_int (String.get_int32_be png 16), Int32.to_int (String.get_int32_be png 20))

let%test_unit "a drawing is drawn at the size that is asked for" =
  let logo =
    Bytes.of_string
      {|<?xml version="1.0"?>
<svg xmlns="http://www.w3.org/2000/svg" width="100" height="50" viewBox="0 0 100 50"><rect width="100" height="50" rx="8" fill="#c25b34"/></svg>|}
  in
  let is what size ?(of_ = logo) op = Hunt_unit.check what (png_size (made of_ Format.Png op) = size) in
  is "its own size" (100, 50) Op.default;
  is "a width alone keeps the shape" (400, 200) (sized (Geometry.Width 400));
  is "all of it in a box" (64, 32) (sized (Geometry.Box (64, 64)));
  is "or a box full of it" (64, 64) (sized ~fit:Op.Cover (Geometry.Box (64, 64)));
  is "one without a prolog" (8, 8) ~of_:(Bytes.of_string "\n  <svg xmlns=\"http://www.w3.org/2000/svg\" width=\"8\" height=\"8\"/>") Op.default

let%test "what is no picture is an error and no exception, and a drawing with text says what to do" =
  let error text = Result.fold ~ok:(fun _ -> "") ~error:Fun.id (process ~input:(Bytes.of_string text) ~format:Format.Png ~op:Op.default) in
  error "not an image" <> ""
  && error "<svg xmlns=\"http://www.w3.org/2000/svg\"><rect" <> ""
  && Hunt_unit.contains (error {|<svg xmlns="http://www.w3.org/2000/svg" width="10" height="10"><text>hi</text></svg>|}) "paths"
