(* See compiled_with.mli. *)

module Side = Fennec_loop.Side

type kept = (string * ((float * int) * string)) list (* how it looked, and the digest of what is in it *)

let place ~root ~folder = Build_dir.in_build_root ~root (".fennec-compiled-with-" ^ String.sub (Digest.to_hex (Digest.string folder)) 0 8)

(* its text says itself that all of it is there, and that it is one of these *)
let version = "1"
let write file (kept : kept) = let text = Marshal.to_string kept [] in Side.write file (version ^ Digest.string (version ^ text) ^ text)

let read file : kept =
  match In_channel.with_open_bin file In_channel.input_all with
  | said when String.length said > 17 ->
    let text = String.sub said 17 (String.length said - 17) in
    if String.sub said 0 17 = version ^ Digest.string (version ^ text) then Marshal.from_string text 0 else []
  | _ | (exception Sys_error _) -> []

let digest file = try Digest.file file with Sys_error _ -> ""

let keep ~root ~folder foundation =
  let file = place ~root ~folder in
  let before = Hashtbl.of_seq (List.to_seq (read file)) in
  let about file = let now = Side.stamp file in match Hashtbl.find_opt before file with Some (was, digest) when was = now -> (now, digest) | _ -> (now, digest file) in
  write file (List.map (fun file -> (file, about file)) foundation)

let is_another ~root ~folder = List.exists (fun (file, (was, said)) -> Side.stamp file <> was && digest file <> said) (read (place ~root ~folder))

let%test_unit "a package is another one when it has other code, and not when it has been installed again" =
  Hunt_unit.with_files [ ("fur.cma", "code"); ("shop/dune", "") ] (fun root ->
      let is what expected = Hunt_unit.check what (is_another ~root ~folder:"shop" = expected) in
      let install text = Side.write (Filename.concat root "fur.cma") text; Unix.utimes (Filename.concat root "fur.cma") 1. (Random.float 1e9) in
      is "nothing is known" false;
      keep ~root ~folder:"shop" [ Filename.concat root "fur.cma" ];
      is "as it was" false;
      install "code";
      is "installed again" false;
      install "other code";
      is "other code" true;
      Sys.remove (Filename.concat root "fur.cma");
      is "none" true;
      Side.write (place ~root ~folder:"shop") "1 and something else";
      is "what is no such text" false)
