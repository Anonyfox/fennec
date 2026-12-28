let forms files =
  let worthwhile = 1024 in
  let texts = Array.of_list (List.filter (fun (name, bytes) -> Paw.Mime.compressible (Paw.Mime.of_path name) && String.length bytes >= worthwhile) files) in
  let small = Array.make (Array.length texts) None and next = Atomic.make 0 in
  let rec work () =
    let i = Atomic.fetch_and_add next 1 in
    if i < Array.length texts then begin
      let name, bytes = texts.(i) in
      let form = Fennec_buildkit.brotli bytes in
      if String.length form < String.length bytes then small.(i) <- Some (name ^ ".br", form);
      work ()
    end
  in
  let others = List.init (min (Array.length texts) (Domain.recommended_domain_count ()) - 1) (fun _ -> Domain.spawn work) in
  work ();
  List.iter Domain.join others;
  List.filter_map Fun.id (Array.to_list small)

let%test "a script has a smaller form, and a picture or a few words have none" =
  let text = String.concat ";" (List.init 300 (fun i -> "fox" ^ string_of_int i)) in
  match forms [ ("app.js", text); ("fox.webp", text); ("robots.txt", "all may come") ] with [ ("app.js.br", form) ] -> String.length form < 900 | _ -> false
