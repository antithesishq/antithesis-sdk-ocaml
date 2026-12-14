module Yojson = struct
  type t = Yojson.Safe.t

  module Primitives = Ppx_yojson_conv_lib.Yojson_conv.Primitives
  module S = Antithesis.Json.Serializer

  let rec serialize = function
    | `Null -> S.null
    | `Bool b -> S.bool b
    | `Int i -> S.int i
    | `Intlit n -> S.number n
    | `Float f -> S.float f
    | `String str -> S.string str
    | `List l | `Tuple l ->
      S.array (fun es -> List.iter (fun x -> S.element (serialize x) es) l)
    | `Variant (tag, None) -> S.string tag
    | `Variant (tag, Some x) ->
      S.array (fun es ->
        S.element (S.string tag) es;
        S.element (serialize x) es)
    | `Assoc fields ->
      S.object_ (fun fs ->
        List.iter (fun (key, value) -> S.field key (serialize value) fs) fields)
  ;;

  let serialize : t -> Antithesis.Json.value = serialize
end
