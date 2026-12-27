type endpoint = { name : string; host : string; pages : string list Lazy.t }

let endpoints : endpoint list ref = ref []

(* a name that the endpoint answers to *)
let host_of hosts =
  match List.find_map (fun host -> match Paw.Host_pattern.of_string host with Ok (Exact name) -> Some name | _ -> None) hosts with
  | Some name -> name
  | None -> ( match hosts with first :: _ when String.starts_with ~prefix:"*." first -> "check" ^ String.sub first 1 (String.length first - 1) | _ -> "localhost")

let%test "a host that is answered" =
  host_of [ "*" ] = "localhost" && host_of [ "*.dens.example" ] = "check.dens.example" && host_of [ "*.dens.example"; "dens.example" ] = "dens.example"

(* An app may have hundreds, and only a check asks for them. *)
let expect ~name ~hosts patterns =
  let pages = lazy (List.sort_uniq String.compare (List.filter (fun at -> not (String.contains at ':' || String.contains at '*')) patterns)) in
  endpoints := { name; host = host_of hosts; pages } :: List.filter (fun one -> one.name <> name) !endpoints

let free_port () =
  let socket = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> Unix.close socket) @@ fun () ->
  Unix.bind socket (ADDR_INET (Unix.inet_addr_loopback, 0));
  match Unix.getsockname socket with ADDR_INET (_, port) -> port | ADDR_UNIX _ -> assert false

let port = ref 0

let prepare () =
  port := free_port ();
  List.iter
    (fun (name, value) -> Unix.putenv name value)
    [ (Fennec_address.variable, Fennec_address.memory); ("MAIL_URL", ""); ("FENNEC_HOST", "127.0.0.1"); ("FENNEC_PORT", string_of_int !port); ("FENNEC_SECRET", String.make 32 'c') ]

let ask ~net =
  let of_endpoint one =
    List.filter_map
      (fun at ->
        let wrong why = Some (Printf.sprintf "%s%s %s" (if List.length !endpoints > 1 then one.name ^ " " else "") at why) in
        match Paw.Client.request ~net ~patience:10. ~headers:[ ("Host", one.host) ] (Printf.sprintf "http://127.0.0.1:%d%s" !port at) with
        | { status; _ } when status < 500 -> None
        | { status; _ } -> wrong (Printf.sprintf "answers %d" status)
        | exception Failure why -> wrong ("does not answer: " ^ why))
      (Lazy.force one.pages)
  in
  let several = List.rev !endpoints in
  let wrong = List.concat_map of_endpoint several in
  (List.fold_left (fun sum one -> sum + List.length (Lazy.force one.pages)) 0 several - List.length wrong, wrong)
