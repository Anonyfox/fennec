(* a letter for each byte is what an OCaml text is in a script; one that has others was JavaScript's own *)
let of_units units =
  if List.for_all (fun u -> u < 256) units then String.of_seq (Seq.map Char.chr (List.to_seq units))
  else begin
    let out = Buffer.create 32 in
    let add u = Buffer.add_utf_8_uchar out (if Uchar.is_valid u then Uchar.of_int u else Uchar.rep) in
    let rec go = function
      | high :: low :: rest when high land 0xFC00 = 0xD800 && low land 0xFC00 = 0xDC00 -> add (0x10000 + ((high land 0x3FF) lsl 10) + (low land 0x3FF)); go rest
      | u :: rest -> add u; go rest
      | [] -> ()
    in
    go units;
    Buffer.contents out
  end

let all script =
  let n = String.length script and found = Hashtbl.create 1024 in
  let hex from count = if from + count > n then None else int_of_string_opt ("0x" ^ String.sub script from count) in
  (* the units of the text that begins here, newest first, and where it is over *)
  let rec text quote units i =
    if i >= n || script.[i] = '\n' then None
    else
      match script.[i] with
      | c when c = quote -> Some (List.rev units, i + 1)
      | '\\' when i + 1 < n -> (
        match script.[i + 1] with
        | 'x' -> Option.bind (hex (i + 2) 2) (fun u -> text quote (u :: units) (i + 4))
        | 'u' when i + 2 < n && script.[i + 2] = '{' -> (
          match String.index_from_opt script i '}' with
          | Some stop -> Option.bind (hex (i + 3) (stop - i - 3)) (fun u -> text quote (if u < 0x10000 then u :: units else (0xDC00 + ((u - 0x10000) land 0x3FF)) :: (0xD800 + ((u - 0x10000) lsr 10)) :: units) (stop + 1))
          | None -> None)
        | 'u' -> Option.bind (hex (i + 2) 4) (fun u -> text quote (u :: units) (i + 6))
        | '\n' -> text quote units (i + 2)
        | c -> text quote (Char.code (match c with 'n' -> '\n' | 't' -> '\t' | 'r' -> '\r' | 'b' -> '\b' | 'v' -> '\011' | 'f' -> '\012' | '0' -> '\000' | c -> c) :: units) (i + 2))
      | '\\' -> None
      | c when Char.code c < 128 -> text quote (Char.code c :: units) (i + 1)
      | _ ->
        let c = String.get_utf_8_uchar script i in
        let u = Uchar.to_int (Uchar.utf_decode_uchar c) in
        text quote (if u < 0x10000 then u :: units else (0xDC00 + ((u - 0x10000) land 0x3FF)) :: (0xD800 + ((u - 0x10000) lsr 10)) :: units) (i + Uchar.utf_decode_length c)
  in
  (* From a quote in a regular expression or a comment on, texts and what is between them would change places. So each quote is taken for the
     beginning of one: what is no text of the script is found then too, and does no harm. *)
  let rec go i =
    if i < n then begin
      (match script.[i] with ('"' | '\'' | '`') as quote -> Option.iter (fun (units, _) -> if units <> [] then Hashtbl.replace found (of_units units) ()) (text quote [] (i + 1)) | _ -> ());
      go (i + 1)
    end
  in
  go 0;
  found

let%test "a text is the same however a script writes it" =
  let has script text = Hashtbl.mem (all script) text in
  has {|f("Tsch\xc3\xbcs")|} "Tschüs" && has {|f("Tschüs €")|} "Tschüs €" && has {|'it\'s "x"'|} {|it's "x"|} && has {|"\u20ac \u{1f98a}"|} "€ 🦊" && has {|/"/;f("a\nb")|} "a\nb" && has "`Hi`" "Hi"
  && not (has {|f("Open it")|} "Open")
