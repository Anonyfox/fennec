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

    let v file codec make = Island.v file (json codec) make
  end
end

include All
module Fur = All
