module Sexp = struct
  type t = Sexplib0.Sexp.t

  module Primitives = Sexplib0.Sexp_conv
  module S = Antithesis.Json.Serializer

  (* Atoms become strings and lists become arrays, e.g. [((count 2))] becomes
     [[["count","2"]]]. *)
  let rec serialize : t -> Antithesis.Json.value = function
    | Atom a -> S.string a
    | List l -> S.array (fun es -> List.iter (fun x -> S.element (serialize x) es) l)
  ;;
end
