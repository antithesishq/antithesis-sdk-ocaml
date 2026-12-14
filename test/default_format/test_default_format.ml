let%expect_test "-antithesis-format sets the default format" =
  Antithesis.Private.Raw.Writer.For_testing.capture ~on_emit:print_endline (fun () ->
    [%antithesis.event "checkpoint" { n : int = 1; names : string list = [ "a"; "b" ] }]);
  [%expect {| {"checkpoint":{"n":"1","names":["a","b"]}} |}]
;;
