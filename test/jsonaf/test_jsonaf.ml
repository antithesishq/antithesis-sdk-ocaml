open! Core
open Jsonaf.Export

type payload =
  { count : int
  ; label : string
  }
[@@deriving jsonaf, sexp_of]

let%expect_test "jsonaf format" =
  let payload = { count = 2; label = "two" } in
  Antithesis.Private.Raw.Writer.For_testing.capture ~on_emit:print_endline (fun () ->
    [%antithesis.event
      "checkpoint"
        { payload : payload
        ; ints : int list = [ 1; 2 ]
        ; as_sexp : payload = payload [@sexp]
        } [@jsonaf]]);
  [%expect
    {| {"checkpoint":{"payload":{"count":2,"label":"two"},"ints":[1,2],"as_sexp":[["count","2"],["label","two"]]}} |}]
;;
