include Burrow_sift.Sift

type 'a args = { encode : 'a -> Bson.t list; decode : Bson.t list -> ('a, string) result }

let encode_args a = a.encode
let decode_args a = a.decode
let read codec b = Result.map_error errors_to_string (decode codec b)

let expects n got =
  Error (Printf.sprintf "expected %s, got %d" (match n with 0 -> "no arguments" | 1 -> "1 argument" | n -> string_of_int n ^ " arguments") (List.length got))

let a0 = { encode = (fun () -> []); decode = (function [] -> Ok () | got -> expects 0 got) }
let a1 c = { encode = (fun v -> [ to_bson c v ]); decode = (function [ v ] -> read c v | got -> expects 1 got) }

let both x y = match (x, y) with Ok x, Ok y -> Ok (x, y) | Error why, _ | _, Error why -> Error why

let a2 c d =
  {
    encode = (fun (v, w) -> [ to_bson c v; to_bson d w ]);
    decode = (function [ v; w ] -> both (read c v) (read d w) | got -> expects 2 got);
  }

let a3 c d e =
  {
    encode = (fun (u, v, w) -> [ to_bson c u; to_bson d v; to_bson e w ]);
    decode = (function [ u; v; w ] -> Result.map (fun ((u, v), w) -> (u, v, w)) (both (both (read c u) (read d v)) (read e w)) | got -> expects 3 got);
  }
