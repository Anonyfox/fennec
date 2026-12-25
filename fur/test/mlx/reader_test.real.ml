open Extend_protocol.Reader

(* merlin starts a reader by its name, so it has to be on the path under that *)
let install reader =
  let directory = Filename.temp_dir "fur" "reader" in
  let reader = if Filename.is_relative reader then Filename.concat (Sys.getcwd ()) reader else reader in
  Unix.symlink reader (Filename.concat directory "ocamlmerlin-fur");
  directory

let ask ?(reader = "fur") text request =
  let driver = Extend_driver.run reader in
  Fun.protect
    ~finally:(fun () -> Extend_driver.stop driver)
    (fun () ->
      ignore (Extend_driver.reader driver (Req_load { path = "card.mlx"; flags = []; text }));
      Extend_driver.reader driver request)

let tree ?reader text = match ask ?reader text Req_parse with Res_parse (Structure tree) -> tree | _ -> failwith "no tree"

(* the mistakes in a tree with their places, and the names with theirs *)
let look tree =
  let mistakes = ref [] and names = ref [] in
  let column (l : Location.t) = (l.loc_start.pos_lnum, l.loc_start.pos_cnum - l.loc_start.pos_bol) in
  let expr self (e : Parsetree.expression) =
    (match e.pexp_desc with
    | Pexp_extension ({ txt = "ocaml.error" | "merlin.syntax-error"; _ }, _) -> mistakes := column e.pexp_loc :: !mistakes
    | Pexp_ident { txt; _ } -> names := (String.concat "." (Longident.flatten txt), column e.pexp_loc) :: !names
    | _ -> ());
    Ast_iterator.default_iterator.expr self e
  in
  let iterator = { Ast_iterator.default_iterator with expr } in
  iterator.structure iterator tree;
  (!mistakes, !names)

let failed = ref false
let check name good = if not good then (failed := true; Printf.printf "FAIL %s\n" name)

let page = "let view =\n  <main class=\"page\">\n    <h1>Welcome to the site</h1>\n    <p>todos: {List.length items}</p>\n  </main>\n"

let checks () =
  let mistakes, names = look (tree page) in
  check "a page has no mistake" (mistakes = []);
  check "a name is where it is written" (List.assoc_opt "List.length" names = Some (4, 15));
  check "a file that is broken has its mistake where it is"
    (match look (tree "let a = 1\nlet v = <p>oops {1 + }</p>\n") with (2, _) :: _, _ -> true | _ -> false)

let run reader =
  let directory = install reader and path = Sys.getenv "PATH" in
  Unix.putenv "__MERLIN_MASTER_PID" (string_of_int (Unix.getpid ()));
  Unix.putenv "PATH" directory;
  checks ();
  Unix.putenv "PATH" (directory ^ ":" ^ path);
  (* the reader of mlx itself is there on some machines only *)
  if Sys.command "command -v ocamlmerlin-mlx >/dev/null 2>&1" = 0 then begin
    checks ();
    let same = "let view = <main className=\"page\"><p>\"hello\"</p></main>" in
    check "what mlx reads by itself is told as it does" (tree same = tree ~reader:"mlx" same);
    check "around a mistake the rest is still read" (List.mem_assoc "after" (snd (look (tree "let v = <p>oops {1 + }</p>\nlet x = after\n"))))
  end;
  Unix.unlink (Filename.concat directory "ocamlmerlin-fur");
  Unix.rmdir directory;
  if !failed then exit 1
