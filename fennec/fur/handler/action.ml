let key = "do"
let place = "/_do/"
let address ~component name = place ^ component ^ "/" ^ name

let link ?component name values =
  match component with None -> Fur.Url.with_query "" ((key, name) :: values) | Some component -> Fur.Url.with_query (address ~component name) values

let%test "a link stays at its page, and holds any text" =
  link "remove" [ ("user", "u1") ] = "?do=remove&user=u1" && link "rename" [ ("to", "a&b=c") ] = "?do=rename&to=a%26b%3Dc"

let%test "that of a component is the same on every page" = link ~component:"add_to_cart" "add" [ ("slug", "tea") ] = "/_do/add_to_cart/add?slug=tea" && link ~component:"bell" "off" [] = "/_do/bell/off"

let number x = if Float.is_integer x && Float.abs x < 1e15 then Printf.sprintf "%.0f" x else Printf.sprintf "%.17g" x

let scalar : Bson.t -> string option = function
  | String s | Object_id s | Decimal128 s | Symbol s -> Some s
  | Int n -> Some (string_of_int n)
  | Int64 n | Date n -> Some (Int64.to_string n)
  | Float x -> Some (number x)
  | Bool true -> Some "true"
  | _ -> None

let value codec v = Option.value (scalar (Sift.to_bson codec v)) ~default:""

let%test "a value is written as an input would send it" =
  value Sift.int 3 = "3" && value Sift.string "a b" = "a b" && value Sift.bool true = "true" && value Sift.bool false = "" && value Sift.float 0.25 = "0.25"
