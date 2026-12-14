type payload =
  { count : int
  ; label : string
  }

let json_of_payload { count; label } =
  Antithesis.Json.serialize
    (`Object [ "count", `Number (Int.to_string count); "label", `String label ])
;;

module Id = struct
  type t = int

  let json_of_t : t -> Antithesis.Json.value = Antithesis.Json.Primitives.json_of_int
end

let _check (n : int) (msg : string) =
  let messages = [ msg ] in
  let payload = { count = n; label = msg } in
  [%antithesis.event "started"];
  [%antithesis.event
    "checkpoint"
      { n : int
      ; message : string = msg
      ; messages : string list
      ; payload : payload
      ; pair : int * string = n, msg
      ; point : x:int * y:string = ~x:n, ~y:msg
      ; nested : int option list = [ Some n ]
      ; id = (n : Id.t)
      }]
;;

let _setup (n : int) =
  [%antithesis.setup_complete];
  [%antithesis.setup_complete { n : int; label : string = "ready" }]
;;
