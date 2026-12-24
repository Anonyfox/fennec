(* What the address of a client says: which rules it falls under, and whom a limit counts.

   One of IPv6 says less than one of IPv4. Whoever has a connection has at least 2^64 of them, all of which begin with the same 64
   bits, and can take another one for each request. *)

(* 203.0.113.7 as it comes over a socket for both families: ::ffff:203.0.113.7 *)
let mapped = String.make 10 '\000' ^ "\255\255"

let plain (address : Eio.Net.Ipaddr.v4v6) : Eio.Net.Ipaddr.v4v6 =
  let bytes = (address :> string) in
  if String.length bytes = 16 && String.starts_with ~prefix:mapped bytes then Eio.Net.Ipaddr.of_raw (String.sub bytes 12 4) else address

let to_string address = Format.asprintf "%a" Eio.Net.Ipaddr.pp address

(* four of them, or sixteen *)
let bytes text =
  match Unix.inet_addr_of_string text with
  | address -> Some (plain (Eio_unix.Net.Ipaddr.of_unix address) :> string)
  | exception Failure _ -> None

type range = { start : string; bits : int }

let range text =
  let first address bits =
    match bytes address with
    | Some start when 0 <= bits && bits <= 8 * String.length start -> Some { start; bits }
    | _ -> None
  in
  let found =
    match String.split_on_char '/' text with
    | [ address ] -> Option.map (fun start -> { start; bits = 8 * String.length start }) (bytes address)
    | [ address; bits ] -> Option.bind (int_of_string_opt bits) (first address)
    | _ -> None
  in
  match found with
  | Some range -> range
  | None -> invalid_arg (Printf.sprintf "%S is no address, such as 203.0.113.7 or 2001:db8::1, and no range of them, such as 10.0.0.0/8 or 2001:db8::/32" text)

(* the first [bits] of both are the same *)
let begin_alike a b bits =
  let whole = bits / 8 and rest = bits mod 8 in
  let rec same i = i = whole || (a.[i] = b.[i] && same (i + 1)) in
  same 0 && (rest = 0 || (Char.code a.[whole] lxor Char.code b.[whole]) lsr (8 - rest) = 0)

let within ranges text =
  match bytes text with
  | None -> false
  | Some address -> List.exists (fun { start; bits } -> String.length start = String.length address && begin_alike start address bits) ranges

let counts_as text =
  if not (String.contains text ':') then text
  else
    match bytes text with
    | None -> text
    | Some address when String.length address = 4 -> to_string (Eio.Net.Ipaddr.of_raw address)
    | Some address -> to_string (Eio.Net.Ipaddr.of_raw (String.sub address 0 8 ^ String.make 8 '\000')) ^ "/64"

(* ──── tests ──── *)

let%test_unit "a range has the addresses that begin with its bits" =
  let check rule yes no =
    let within = within [ range rule ] in
    List.iter (fun ip -> Hunt_unit.check (ip ^ " is in " ^ rule) (within ip)) yes;
    List.iter (fun ip -> Hunt_unit.check (ip ^ " is not in " ^ rule) (not (within ip))) no
  in
  check "10.0.0.0/8" [ "10.0.0.0"; "10.255.3.9" ] [ "11.0.0.0"; "::a00:1"; "unknown"; "" ];
  check "192.168.1.128/25" [ "192.168.1.200" ] [ "192.168.1.5" ];
  check "203.0.113.7" [ "203.0.113.7"; "::ffff:203.0.113.7" ] [ "203.0.113.8" ];
  check "0.0.0.0/0" [ "8.8.8.8" ] [ "2001:db8::1" ];
  check "2001:db8::/32" [ "2001:db8::1"; "2001:0DB8:ffff:0:0:0:0:1" ] [ "2001:db9::1"; "32.1.13.184" ];
  check "2001:db8:0:8000::/49" [ "2001:db8:0:8001::1" ] [ "2001:db8:0:7fff::1" ];
  check "::1" [ "::1"; "0:0:0:0:0:0:0:1" ] [ "::2"; "127.0.0.1" ]

let%test_unit "what is no range is refused when it is made" =
  let is_refused text = Hunt_unit.check_raises (Printf.sprintf "%S" text) (function Invalid_argument _ -> true | _ -> false) (fun () -> range text) in
  List.iter is_refused
    [ ""; "10.0.0"; "10.0.0.0/33"; "10.0.0.0/-1"; "10.0.0.0/"; "10.0.0.0/8/8"; "example.com"; "2001:db8::/129"; "300.1.1.1" ]

let%test "whoever has a whole network of addresses counts once" =
  counts_as "2001:db8:1:2:3:4:5:6" = "2001:db8:1:2::/64"
  && counts_as "2001:db8:1:2::1" = "2001:db8:1:2::/64"
  && counts_as "2001:db8:1:3::1" <> "2001:db8:1:2::/64"
  && List.map counts_as [ "203.0.113.7"; "::ffff:203.0.113.7"; "somebody:else" ] = [ "203.0.113.7"; "203.0.113.7"; "somebody:else" ]
