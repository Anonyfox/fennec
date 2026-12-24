(* Without help from the processor (there is none on ARM, as far as our library is concerned), each key of AES-GCM begins with a table
   of 64 KB, which takes a millisecond, and a connection has several such keys. ChaCha20 has no table, and goes through the data faster
   as well. With that help AES-GCM is the fastest of all.

   And up to TLS 1.2 the name of a cipher says how both sides agree on a key: on a curve that takes a tenth of what it does with large
   numbers. *)
let in_order ~aes_in_hardware ciphers =
  let agreeing = function #Tls.Ciphersuite.ciphersuite13 -> 0 | one -> if Tls.Ciphersuite.ecdhe one then 1 else 2 in
  let encrypting one =
    match Tls.Ciphersuite.ciphersuite_privprot one with
    | `AEAD CHACHA20_POLY1305 -> if aes_in_hardware then 1 else 0
    | _ -> if aes_in_hardware then 0 else 1
  in
  List.stable_sort (fun a b -> compare (agreeing a, encrypting a) (agreeing b, encrypting b)) ciphers

let ours = in_order ~aes_in_hardware:(List.mem `GHASH Mirage_crypto.accelerated) Tls.Config.Ciphers.default

let%test "the same ciphers, and first what is cheap with or without help from the processor" =
  let default = Tls.Config.Ciphers.default in
  let first ~aes_in_hardware =
    let all = in_order ~aes_in_hardware default in
    assert (List.sort compare all = List.sort compare default);
    let where what = List.find what all in
    ( where Tls.Ciphersuite.ciphersuite_tls13,
      where (fun one -> not (Tls.Ciphersuite.ciphersuite_tls13 one)),
      where (fun one -> Tls.Ciphersuite.ciphersuite_keytype one = `EC) )
  in
  first ~aes_in_hardware:false = (`CHACHA20_POLY1305_SHA256, `ECDHE_RSA_WITH_CHACHA20_POLY1305_SHA256, `ECDHE_ECDSA_WITH_CHACHA20_POLY1305_SHA256)
  && first ~aes_in_hardware:true = (`AES_128_GCM_SHA256, `ECDHE_RSA_WITH_AES_128_GCM_SHA256, `ECDHE_ECDSA_WITH_AES_128_GCM_SHA256)
