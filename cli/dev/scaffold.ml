(* Scaffold primitives shared by the codegen commands (`fennec new`, `fennec gen app`): sanitize a name
   into a valid library component, substitute placeholders in a template, and write files to disk. Kept
   apart so each scaffolder's own module stays about WHAT it emits, not the plumbing of emitting. *)

(* lowercase, collapse non-alphanumeric runs to '_', prefix a leading digit with '_' → a valid OCaml
   library / package component. "my-cool-app" → "my_cool_app"; "3d" → "_3d"; "" → "app". *)
let lib_name_of (raw : string) : string =
  let b = Buffer.create (String.length raw) in
  String.iter
    (fun c ->
      let c = Char.lowercase_ascii c in
      if (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') then Buffer.add_char b c
      else Buffer.add_char b '_')
    raw;
  let s = Buffer.contents b in
  let s =
    let parts = String.split_on_char '_' s |> List.filter (fun p -> p <> "") in
    String.concat "_" parts
  in
  let s = if s = "" then "app" else s in
  if s.[0] >= '0' && s.[0] <= '9' then "_" ^ s else s

(* replace every occurrence of [find] with [repl] — plain substitution, NOT Printf, so template bodies
   can contain % and { freely. *)
let subst ~find ~repl s =
  let flen = String.length find and slen = String.length s in
  let b = Buffer.create slen in
  let i = ref 0 in
  while !i < slen do
    if !i + flen <= slen && String.sub s !i flen = find then (Buffer.add_string b repl; i := !i + flen)
    else (Buffer.add_char b s.[!i]; incr i)
  done;
  Buffer.contents b

let rec mkdir_p dir =
  if dir = "" || dir = "." || dir = "/" || Sys.file_exists dir then ()
  else begin
    mkdir_p (Filename.dirname dir);
    (try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())
  end

let write_file path contents =
  mkdir_p (Filename.dirname path);
  Out_channel.with_open_bin path (fun oc -> Out_channel.output_string oc contents)

(* ── tests ──────────────────────────────────────────────────────────────────────────────────────── *)

let%test "lib_name_of: dashes → underscores" = lib_name_of "my-cool-app" = "my_cool_app"
let%test "lib_name_of: uppercase → lowercase" = lib_name_of "MyApp" = "myapp"
let%test "lib_name_of: leading digit gets prefixed" = lib_name_of "3d" = "_3d"
let%test "lib_name_of: dots and spaces collapse" = lib_name_of "foo.bar baz" = "foo_bar_baz"
let%test "lib_name_of: empty → app" = lib_name_of "" = "app"
let%test "lib_name_of: collapses repeated separators" = lib_name_of "a--b__c" = "a_b_c"
let%test "subst: replaces every occurrence" = subst ~find:"x" ~repl:"ab" "xyx" = "abyab"
let%test "subst: leaves % and { intact" = subst ~find:"N" ~repl:"q" "%{N}" = "%{q}"
