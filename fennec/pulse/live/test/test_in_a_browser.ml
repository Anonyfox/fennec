(* A handler or a fetcher in a browser's bundle can be read by everybody. The ppx keeps them out of it in web/; from another
   library, whose copy for the browser is made without the ppx, they arrive, and are refused there. *)

let refused what ~saying give =
  match give () with
  | exception Failure said when String.starts_with ~prefix:saying said -> print_endline ("  ok   " ^ what)
  | exception e ->
      print_endline ("FAIL " ^ what ^ ": " ^ Printexc.to_string e);
      exit 1
  | () ->
      print_endline ("FAIL " ^ what ^ ": it was taken");
      exit 1

let () =
  refused "the fetcher of a Data.local" ~saying:"fennec: the server's fetcher of /weather is in the browser's bundle" (fun () ->
      ignore (Fur.Data.local "weather" ~path:"/weather" ~fallback:"" (Fur.Data.Server_only.fn (fun () -> "sun"))));
  refused "the handler of a method" ~saying:"fennec: the handler of the method \"add_note\" is in the browser's bundle" (fun () ->
      ignore (Rpc.method_ "add_note" ~args:Sift.(a1 string) ~result:Sift.string ~server:(fun _ text -> text) ()))
