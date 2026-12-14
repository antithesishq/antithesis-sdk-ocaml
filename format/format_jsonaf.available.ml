module Jsonaf = struct
  type t = Antithesis.Json.t

  module Primitives = Jsonaf.Export

  let serialize = Antithesis.Json.serialize
end
