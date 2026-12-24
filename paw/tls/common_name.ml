(* The parts of a name have another type since x509 1.2, so it is read from the bytes that stand for it in a certificate,
   which are always the same: {{CN: name}} in DER, with lengths of one byte. *)
let subject name =
  let is tag parts =
    let all = String.concat "" parts in
    Printf.sprintf "%c%c%s" (Char.chr tag) (Char.chr (String.length all)) all
  in
  let common_name = "\x06\x03\x55\x04\x03" in
  if String.length name > 64 then []
  else Result.get_ok (X509.Distinguished_name.decode_der (is 0x30 [ is 0x31 [ is 0x30 [ common_name; is 0x0c [ name ] ] ] ]))

let%test "the subject has the name" =
  String.ends_with ~suffix:"CN=example.com" (Format.asprintf "%a" X509.Distinguished_name.pp (subject "example.com"))

let%test "and none that is too long for it" =
  let of_length n = X509.Distinguished_name.equal (subject (String.make n 'a')) [] in
  (of_length 64, of_length 65) = (false, true)
