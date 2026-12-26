(* In no finished bundle of an app may stand what is the server's.

   How the browser's copy of a file is made has tests of its own (fennec/fur/ppx/test/test_browser_copy.ml). This one looks at
   what comes out in the end: the .js files of the web root, compiled and linked. Of each file below it knows a text that only
   the server uses, which no bundle may have, and one for the browser, which a bundle has to have: of a file that is in no
   bundle at all nothing could be learned.

   (In dune's own dev profile a bundle ends with its source map, and that has the text of all sources, in base64. Neither
   `fennec dev` nor a release makes one.) *)

type file = { app : string; path : string; what : string; the_servers : string; the_browsers : string }

let files =
  [
    {
      app = "site";
      path = "web/components/greeting.mlx";
      what = "a helper of the fetcher of a Data.local";
      the_servers = "FENNEC_COLOCATED_FETCHER";
      the_browsers = "grefetch";
    };
    {
      app = "site";
      path = "web/handlers/demo/greet.mlx";
      what = "a key beside the load of a handler";
      the_servers = "sk-live-d34db33f";
      the_browsers = "server-computed start = ";
    };
    {
      app = "site";
      path = "web/handlers/demo/greet.mlx";
      what = "what an action does";
      the_servers = "One desert fox is enough";
      the_browsers = "rename";
    };
    { app = "crm"; path = "web/methods/move_deal.mlx"; what = "the body of a method"; the_servers = "No such stage"; the_browsers = "move_deal" };
    {
      app = "site";
      path = "web/documents/default.mlx";
      what = "the document shell of an app";
      the_servers = "/_apps/main/vendor.js";
      (* nothing of a shell is the browser's: the app that has it is *)
      the_browsers = "grefetch";
    };
  ]

let read path = In_channel.with_open_bin path In_channel.input_all

let rec bundles dir =
  Sys.readdir dir |> Array.to_list
  |> List.concat_map (fun name ->
         let path = Filename.concat dir name in
         if Sys.is_directory path then bundles path else if name = "main.js" then [ (path, read path) ] else [])

let () =
  let root = Sys.argv.(1) in
  let of_app = List.map (fun app -> (app, bundles (String.concat "/" [ root; app; "webroot" ]))) [ "site"; "crm" ] in
  let contains = Hunt_unit.contains in
  let wrong { app; path; what; the_servers; the_browsers } =
    let bundles = List.assoc app of_app in
    let with_it = List.filter (fun (_, text) -> contains text the_servers) bundles in
    List.map (fun (bundle, _) -> Printf.sprintf "%s has %S, %s (%s)" bundle the_servers what path) with_it
    @ (if contains (read (String.concat "/" [ root; app; path ])) the_servers then []
       else [ Printf.sprintf "%s of %s is without %S, so nothing is known about %s" path app the_servers what ])
    @
    if List.exists (fun (_, text) -> contains text the_browsers) bundles then []
    else [ Printf.sprintf "no bundle of %s has %S of %s, so nothing is known about %s" app the_browsers path what ]
  in
  match List.concat_map wrong files with
  | [] -> Printf.printf "%d bundles, none with a part of the server's\n" (List.length (List.concat_map snd of_app))
  | wrong ->
      List.iter prerr_endline wrong;
      exit 1
