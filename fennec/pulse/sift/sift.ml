include Burrow_sift.Sift

type 'a args = { encode : 'a -> Bson.t list; decode : Bson.t list -> ('a, string) result }

let encode_args a = a.encode
let decode_args a = a.decode
let read codec b = Result.map_error errors_to_string (decode codec b)

let expects n got =
  let expected = match n with 0 -> "no arguments" | 1 -> "1 argument" | n -> string_of_int n ^ " arguments" in
  Error (String.concat "" [ "expected "; expected; ", got "; string_of_int (List.length got) ])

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

let also c rest =
  let decode = function v :: others -> both (read c v) (rest.decode others) | [] -> Error "an argument is missing" in
  { encode = (fun (v, others) -> to_bson c v :: rest.encode others); decode }

let%test "arguments one after the other are as many as are named" =
  let named = also int (also string (also bool (also float a0))) in
  let given = (1, ("b", (true, (0.5, ())))) in
  let sent = encode_args named given in
  sent = [ Bson.int 1; Bson.str "b"; Bson.Bool true; Bson.float 0.5 ]
  && decode_args named sent = Ok given
  && List.for_all (fun sent -> Result.is_error (decode_args named sent)) [ []; List.tl sent; sent @ [ Bson.Null ]; Bson.str "a" :: List.tl sent ]

let%test "a list of arguments has as many as are taken, and each is what its codec says" =
  encode_args (a3 int string bool) (1, "b", true) = [ Bson.int 1; Bson.str "b"; Bson.Bool true ]
  && encode_args a0 () = []
  && decode_args (a3 int string bool) [ Bson.int 1; Bson.str "b"; Bson.Bool true ] = Ok (1, "b", true)
  && decode_args (a2 int bool) [ Bson.int 1 ] = Error "expected 2 arguments, got 1"
  && decode_args (a1 int) [] = Error "expected 1 argument, got 0"
  && decode_args a0 [ Bson.int 1 ] = Error "expected no arguments, got 1"
  && decode_args (a2 int string) [ Bson.int 1; Bson.int 2 ] = Error "expected string, got int"
