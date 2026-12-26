type t = { file : string; stamp : (float * int) option; said : (string * string) list; mistakes : string list }

let is_name name =
  name <> "" && (not (name.[0] >= '0' && name.[0] <= '9')) && String.for_all (function 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' -> true | _ -> false) name

(* As a shell would read it: ['…'] is as it stands, ["…"] knows \n, and both may go over several lines, as the key of a certificate does. *)
let parse text =
  let n = String.length text in
  let end_of_line i = match String.index_from_opt text i '\n' with Some j -> j | None -> n in
  let rec quoted quote buffer i =
    if i >= n then None
    else
      match text.[i] with
      | c when c = quote -> Some (Buffer.contents buffer, i + 1)
      | '\\' when quote = '"' && i + 1 < n ->
        Buffer.add_char buffer (match text.[i + 1] with 'n' -> '\n' | 't' -> '\t' | c -> c);
        quoted quote buffer (i + 2)
      | c -> Buffer.add_char buffer c; quoted quote buffer (i + 1)
  in
  let plain i =
    let rec until j = if j >= n || text.[j] = '\n' || (text.[j] = '#' && j > i && (text.[j - 1] = ' ' || text.[j - 1] = '\t')) then j else until (j + 1) in
    String.trim (String.sub text i (until i - i))
  in
  let rec lines i number said mistakes =
    if i >= n then (List.rev said, List.rev mistakes)
    else begin
      let stop = end_of_line i in
      let line = String.trim (String.sub text i (stop - i)) in
      let on ?(from = i) ?(said = said) ?(mistakes = mistakes) () =
        let stop = end_of_line (min n from) in
        let passed = ref 1 in
        String.iter (fun c -> if c = '\n' then incr passed) (String.sub text i (stop - i));
        lines (stop + 1) (number + !passed) said mistakes
      in
      let wrong why = on ~mistakes:(Printf.sprintf "line %d %s" number why :: mistakes) () in
      if line = "" || line.[0] = '#' then on ()
      else
        match String.index_from_opt text i '=' with
        | Some at when at < stop -> (
          let name = String.trim (String.sub text i (at - i)) in
          let name = if String.starts_with ~prefix:"export " name then String.trim (String.sub name 7 (String.length name - 7)) else name in
          let rec after_spaces j = if j < stop && (text.[j] = ' ' || text.[j] = '\t') then after_spaces (j + 1) else j in
          let value = after_spaces (at + 1) in
          if not (is_name name) then wrong "has no name in front of its ="
          else if value < n && (text.[value] = '"' || text.[value] = '\'') then
            match quoted text.[value] (Buffer.create 64) (value + 1) with
            | Some (value, from) -> on ~from ~said:((name, value) :: said) ()
            | None -> wrong "begins with a quotation mark, and none ends it"
          else on ~said:((name, plain value) :: said) ())
        | _ -> wrong "is not like NAME=value"
    end
  in
  lines 0 1 [] []

let%test "names and values, as a shell reads them" =
  parse "# keys\nSTRIPE_KEY=sk_test_1 # mine\n\nexport CITY = 'New York'\nHELLO=\"a\\nb # c\"\nURL=https://a.example/#top\nNOTHING=\n"
  = ([ ("STRIPE_KEY", "sk_test_1"); ("CITY", "New York"); ("HELLO", "a\nb # c"); ("URL", "https://a.example/#top"); ("NOTHING", "") ], [])

let%test "a key over several lines, and the number of a line after it" =
  parse "KEY=\"-----BEGIN\nabc\n-----END\"\nwhat\n" = ([ ("KEY", "-----BEGIN\nabc\n-----END") ], [ "line 4 is not like NAME=value" ])

let%test "a line that says nothing is told, and never what stands in it" =
  parse "sk_live_1\n=x\nA='b\nC=1" = ([ ("C", "1") ], [ "line 1 is not like NAME=value"; "line 2 has no name in front of its ="; "line 3 begins with a quotation mark, and none ends it" ])

let stamp file = match Unix.stat file with { st_mtime; st_ino; _ } -> Some (st_mtime, st_ino) | exception Unix.Unix_error _ -> None

(* 1 is no, 0 is yes, anything else is no repository or no git *)
let git_would_take ~home = (Command.run [ "git"; "-C"; home; "check-ignore"; "-q"; ".env" ]).status = WEXITED 1

let given = lazy (List.filter_map (fun set -> Option.map (String.sub set 0) (String.index_opt set '=')) (Array.to_list (Unix.environment ())))

let read ~home =
  let given = Lazy.force given in
  let file = Filename.concat home ".env" in
  let stamp = stamp file in
  if Sys.getenv_opt Fennec_host.Dev_proto.env_test_bin <> None then { file; stamp; said = []; mistakes = [] }
  else match In_channel.with_open_bin file In_channel.input_all with
  | exception Sys_error _ -> { file; stamp; said = []; mistakes = [] }
  | text ->
    let said, mistakes = parse text in
    let mistakes = List.map (Printf.sprintf "%s: %s" file) mistakes in
    let shown = if git_would_take ~home then [ Printf.sprintf "git would take %s with its keys: write .env into .gitignore" file ] else [] in
    { file; stamp; said = List.filter (fun (name, _) -> not (List.mem name given)) said; mistakes = mistakes @ shown }

let for_app t = t.said
let mistakes t = t.mistakes
let has_changed t = stamp t.file <> t.stamp

let%test "a file that is written anew has changed, and one that is not there says nothing" =
  Hunt_unit.with_files [ ("app/server.ml", "") ] @@ fun root ->
  let home = Filename.concat root "app" in
  let before = read ~home in
  Out_channel.with_open_bin (Filename.concat home ".env") (fun file -> output_string file "PATH=no\nDOT_ENV_TRIED=yes");
  let now = read ~home in
  for_app before = [] && has_changed before && for_app now = [ ("DOT_ENV_TRIED", "yes") ] && not (has_changed now)
