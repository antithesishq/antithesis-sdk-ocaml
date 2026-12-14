module Json = struct
  type t = Antithesis.Json.value

  module Primitives = Antithesis.Json.Primitives

  let serialize json = json
end
