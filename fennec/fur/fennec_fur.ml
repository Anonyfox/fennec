let read model text = Result.map_error Sift.errors_to_string (Sift.decode_json model text)
let json model = { Fur.Json.write = Sift.encode_json model; read = read model }

(* for what is only read, so that no page has to load the writer *)
let reading model = { Fur.Json.write = (fun _ -> assert false); read = read model }

module All = struct
  include Fur

  module Data = struct
    include Data

    let model codec = Data.model (reading codec)
    let model_local codec = Data.model_local (json codec)
    let model_local_client codec = Data.model_local_client (reading codec)
  end

  module Head = struct
    include Head

    module Tag = struct
      include Tag

      let json_ld document = Tag.json_ld (Sift.json_of_bson document)
    end

    let json_ld document = Head.json_ld (Sift.json_of_bson document)
  end

  module Island = struct
    include Island

    (* the browser draws it again, on whatever page it is, so on the server it is drawn as one of the browser: at once, since what is around it is not *)
    let of_both_sides make =
      let on_the_server props () =
        let island = Fur.comp ~cid:"island" (fun () -> make props ()) in
        fun () -> Fur.raw (Fennec_fur_handler.Drawing.during Both_sides (fun () -> Fur.to_html island))
      in
      match Sys.backend_type with Native | Bytecode -> on_the_server | Other _ -> make

    let v file codec make = Island.v file (json codec) (of_both_sides make)
    let plain file make = Island.plain file (of_both_sides (fun () -> make) ())
  end
end

include All
module Fur = All

let%test "an island is drawn as one of the browser on a page that is not, with all that is in it" =
  let seen = ref [] in
  let part () = seen := Fennec_fur_handler.Drawing.now () :: !seen; fun () -> Fur.text "buy" in
  let island = Fur.Island.v "web/components/buy.mlx" Sift.string (fun name () () -> Fur.h "b" [] [ Fur.text name; Fur.comp ~cid:"part" part ]) in
  let page () = Fur.h "main" [] [ Fur.comp ~cid:"part" part; Fur.Island.render island "tea"; Fur.Island.(render (plain "web/components/pay.mlx" part) ()) ] in
  let html = Fur.Data.with_context (fun () -> Fennec_fur_handler.Drawing.during The_server (fun () -> Fur.to_html (page ()))) in
  List.rev !seen = [ Some The_server; Some Both_sides; Some Both_sides ] && Hunt_unit.contains html "<b>teabuy</b></fur-island>"
