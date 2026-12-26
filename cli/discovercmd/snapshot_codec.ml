(* Compress / decompress the discover snapshot blob (zlib / DEFLATE).

   The snapshot is ~37 MB of marshaled API index — text-heavy, so it deflates to a fraction. It is
   embedded in the CLI binary, so compressing it shrinks the binary by ~30 MB. [gen_snapshot] compresses
   the marshaled bytes before emitting the generated [snapshot_data.ml]; that file's loader calls
   {!decompress} ONCE per `fennec discover` invocation, then [Marshal.from_string]s the result.

   One-shot whole-buffer codec over the [zlib] binding (the same library paw uses for HTTP gzip), with
   [Finish] so the deflate stream is complete + self-delimiting — no framing tricks needed. *)

let run (t : 'a Zlib.t) (input : string) : string =
  let n = String.length input in
  let inbuf = Bigarray.Array1.create Bigarray.Char Bigarray.C_layout (max 1 n) in
  if n > 0 then Bigstringaf.blit_from_string input ~src_off:0 inbuf ~dst_off:0 ~len:n;
  t.Zlib.in_buf <- inbuf;
  t.Zlib.in_ofs <- 0;
  t.Zlib.in_len <- n;
  let cap = 0x10000 in
  let out = Bigarray.Array1.create Bigarray.Char Bigarray.C_layout cap in
  let buf = Buffer.create (max 64 n) in
  (* Drive zlib to completion: a big blob produces output across MANY [flate] calls (each fills the
     64 KiB window), so we loop until [Stream_end] — or until a call makes no progress at all (neither
     consumes input nor emits output), the unambiguous "done / stuck" signal. The earlier
     in_len/out_len heuristic exited on the first partially-filled window and truncated the output. *)
  let rec loop () =
    t.Zlib.out_buf <- out;
    t.Zlib.out_ofs <- 0;
    t.Zlib.out_len <- cap;
    let before_in = t.Zlib.in_len in
    let st = Zlib.flate t Zlib.Finish in
    let produced = t.Zlib.out_ofs in
    if produced > 0 then Buffer.add_string buf (Bigstringaf.substring out ~off:0 ~len:produced);
    match st with
    | Zlib.Stream_end -> Buffer.contents buf
    | Zlib.Need_dict -> failwith "snapshot_codec: zlib needs a dictionary"
    | Zlib.Data_error m -> failwith ("snapshot_codec: zlib data error: " ^ m)
    | Zlib.Ok | Zlib.Buf_error ->
      if produced > 0 || t.Zlib.in_len < before_in then loop () else Buffer.contents buf
  in
  loop ()

(* deflate: quickly for the index a dev build reads from disk, which every framework edit writes anew, and
   as small as it gets ([tight]) for the one a release carries *)
let compress ?(tight = false) (s : string) : string = run (Zlib.create_deflate ~level:(if tight then 9 else 1) ()) s

let%test "a repetitive blob actually shrinks" = String.length (compress (String.make 50000 'x')) < 5000

(* inflate (runs once at `fennec discover` startup) *)
let decompress (s : string) : string = run (Zlib.create_inflate ()) s

let%fixture roundtrips s = decompress (compress s) = s

let%test "round-trips the empty string" = roundtrips ""
let%test "round-trips short text" = roundtrips "hello, fennec"
let%test "round-trips binary with NULs + high bytes" = roundtrips "\x00\x01\xff\x80\x00\xfe a/b.mli"
let%test "round-trips a large mixed blob (covers multi-chunk output)" =
  (* ~200 KB: its inflate spans several 64 KiB output windows — all the multi-chunk path needs *)
  let b = Buffer.create 200000 in
  for i = 0 to 7999 do Buffer.add_string b (Printf.sprintf "api:Mod%d.fn -> sig (%c)\n" i (Char.chr (33 + (i mod 90)))) done;
  roundtrips (Buffer.contents b)

(* The whole index as one blob: the snapshot and the long texts' pre-tokenized words ([bags], keyed by
   the very strings the snapshot holds, so marshaling them together stores each text once), deflated. *)
let pack (snapshot : Discover_model.snapshot) (bags : (string * string) array) : string =
  compress (Marshal.to_string (snapshot, bags) [])

(* The inverse, once per process: inflate, unmarshal, and seed {!Normalize} with the words so a query
   never re-tokenizes the index. *)
let unpack (blob : string) : Discover_model.snapshot =
  let snapshot, bags = (Marshal.from_string (decompress blob) 0 : Discover_model.snapshot * (string * string) array) in
  Normalize.preload bags;
  snapshot

let%test "a blob round-trips the snapshot and its words" =
  let s =
    { Discover_model.schema_version = 1; generated_at = "now"; packages = []; public_items = []; api_index = [];
      evidence = []; evidence_index = []; api_evidence_index = [] }
  in
  unpack (pack s [| ("some long text here", "some long text here") |]) = s

(* Where a DEV build's index lives. A release binary embeds the blob (one self-contained file); a dev
   build reads it from beside the binary instead, so the `fennec` every app rule runs (route-gen,
   style-extract, build) never relinks when the index changes — an edit to an example or to the framework
   regenerated and re-embedded it before (~45 s per edit) and re-ran every app's preprocessing with the
   new binary. Looked for: $FENNEC_DISCOVER_SNAPSHOT; the install's share dir (opam, and dune's
   _build/install); the build tree beside cli/fennec.exe; the current directory (the inline tests). *)
let candidates ~exe ~cwd ~env =
  let dir = Filename.dirname exe in
  Option.to_list env
  @ [
      Filename.concat dir "../share/fennec-cli/discover.snapshot";
      Filename.concat dir "discovercmd/discover.snapshot";
      Filename.concat cwd "discover.snapshot";
    ]

let%test "the dev index is looked for beside the binary, in the install, and where the tests run" =
  candidates ~exe:"/p/bin/fennec" ~cwd:"/w" ~env:None
  = [ "/p/bin/../share/fennec-cli/discover.snapshot"; "/p/bin/discovercmd/discover.snapshot"; "/w/discover.snapshot" ]
  && List.hd (candidates ~exe:"/p/bin/fennec" ~cwd:"/w" ~env:(Some "/x.snapshot")) = "/x.snapshot"

let load_installed () : Discover_model.snapshot =
  let paths =
    candidates ~exe:Sys.executable_name ~cwd:(Sys.getcwd ()) ~env:(Sys.getenv_opt "FENNEC_DISCOVER_SNAPSHOT")
  in
  match List.find_opt Sys.file_exists paths with
  | Some path -> unpack (In_channel.with_open_bin path In_channel.input_all)
  | None ->
    raise
      (Sys_error
         ("discover has no index to answer from: this fennec is a development build, whose index is a file of its own. In \
           fennec's repository: dune build cli/discovercmd/discover.snapshot (looked for " ^ String.concat ", " paths ^ ")"))
