let words = [ "token"; "secret"; "password"; "api_key" ]
let is_secret name = List.exists (fun word -> name = word || String.ends_with ~suffix:("_" ^ word) name) words

let of_pattern pattern =
  let found = ref false in
  let part part =
    if part = "" || part.[0] <> ':' then part
    else if is_secret (String.sub part 1 (String.length part - 1)) then (found := true; part)
    else "*"
  in
  let hidden = String.concat "/" (List.map part (String.split_on_char '/' pattern)) in
  if !found then Some hidden else None

let known = ref []
let among patterns = known := List.sort_uniq compare (List.filter_map of_pattern patterns @ !known)
let all () = !known

let%test "a part is a secret by its name" =
  List.map of_pattern [ "/invite/:token"; "/p/:pack/join/:reset_token/*"; "/orders/:id"; "/token"; "/tokens/:id" ]
  = [ Some "/invite/:token"; Some "/p/*/join/:reset_token/*"; None; None; None ]
