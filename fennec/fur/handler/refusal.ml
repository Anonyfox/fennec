exception Refused of { status : int; headers : (string * string) list; why : string }

type t = { status : int; headers : (string * string) list; why : string; mistakes : Sift.error list }

let of_exn = function
  | Refused { status; headers; why } -> Some { status; headers; why; mistakes = [] }
  | Fur.Missing -> Some { status = 404; headers = []; why = "Not found"; mistakes = [] }
  | Fur.Forbidden why -> Some { status = 403; headers = []; why; mistakes = [] }
  | Fur.Invalid { field; reason } -> Some { status = 422; headers = []; why = reason; mistakes = [ Sift.err (Option.to_list field) reason ] }
  | Sift.Invalid mistakes -> Some { status = 422; headers = []; why = Sift.errors_to_string mistakes; mistakes }
  | _ -> None

let%test "each way to say no has a status and a reason, and a mistake its field" =
  let said e = Option.map (fun t -> (t.status, t.why, List.map (fun (m : Sift.error) -> m.path) t.mistakes)) (of_exn e) in
  said (Refused { status = 409; headers = []; why = "taken" }) = Some (409, "taken", []) && said Fur.Missing = Some (404, "Not found", []) && said (Fur.Forbidden "no") = Some (403, "no", [])
  && said (Fur.Invalid { field = Some "name"; reason = "Give it a name" }) = Some (422, "Give it a name", [ [ "name" ] ])
  && Option.map (fun t -> t.status) (of_exn (Sift.Invalid [ Sift.err [ "a" ] "is required" ])) = Some 422 && said Exit = None
