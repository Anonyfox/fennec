(* The URL words the board uses (/search?region=oasis&type=full-time, the post form's <select> values)
   must BE the wire names the codecs store — that is what lets a form model reuse the collection's enums
   and Form.read coerce a submitted value with no mapping table. *)

let check msg c = if c then Printf.printf "  ok: %s\n%!" msg else (Printf.printf "  FAIL: %s\n%!" msg; exit 1)
let wire codec v = Sift.encode_json codec v

let () =
  check "every region's slug is its wire name"
    (List.for_all (fun r -> wire Listing.region_codec r = "\"" ^ Listing.region_slug r ^ "\"") Listing.regions);
  check "every den type's slug is its wire name"
    (List.for_all (fun d -> wire Listing.den_type_codec d = "\"" ^ Listing.den_type_slug d ^ "\"") Listing.den_types);
  check "every status's slug is its wire name"
    (List.for_all (fun s -> wire Listing.status_codec s = "\"" ^ Listing.status_slug s ^ "\"") Listing.statuses);
  check "every report reason's slug is its wire name"
    (List.for_all (fun r -> wire Report.reason_codec r = "\"" ^ Report.reason_slug r ^ "\"") Report.reasons);
  check "slugs read back" (List.for_all (fun d -> Listing.den_type_of_slug (Listing.den_type_slug d) = Some d) Listing.den_types);
  check "salary labels read in thousands"
    (Listing.acorns 38_000 = "38k" && Listing.acorns 38_500 = "38.5k");
  print_endline "wire names: OK"
