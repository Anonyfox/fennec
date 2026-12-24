(* Whom a method's [@limit burst, per_second] counts: a signed-in user, else whoever has the address. With IPv6 that is a whole
   network: another address of it for each call does not help. *)

module R = Fennec_pulse_app.R

let howl =
  Pulse.method_ "howl" ~args:(Sift.a1 Sift.string) ~result:Sift.string
    ~server:(fun _ words -> Pulse.limit ~name:"howl" ~burst:2 ~per_second:0.001 (); words ^ "!")
    ()

let () =
  let calls ?user ip = match R.apply ~user_id:user ~remote_ip:(Some ip) (Method.name howl) [ Bson.String "ow" ] with _ -> true | exception Pulse.Forbidden _ -> false in
  let check what expected got =
    if got <> expected then begin
      prerr_endline ("call limit FAIL: " ^ what);
      exit 1
    end
  in
  check "two at once, and no third" [ true; true; false ] (List.map calls [ "203.0.113.7"; "203.0.113.7"; "203.0.113.7" ]);
  check "somebody else has two, too" [ true ] (List.map calls [ "203.0.113.8" ]);
  check "a network of IPv6 counts once" [ true; true; false; true ] (List.map calls [ "2001:db8:1:2::1"; "2001:db8:1:2::2"; "2001:db8:1:2::3"; "2001:db8:1:3::1" ]);
  check "a user is one wherever they are" [ true; true; false ] (List.map (calls ~user:"ada") [ "203.0.113.7"; "2001:db8:1:2::1"; "198.51.100.1" ]);
  print_endline "call limit: ok"
