(* This directory's dune file clears [ANTITHESIS_SDK_LOCAL_OUTPUT], so the SDK is
   disabled and expanded sites do nothing, including evaluating their details. *)
let%expect_test "details are not evaluated when the SDK is disabled" =
  let evaluated = ref 0 in
  let detail () =
    incr evaluated;
    !evaluated
  in
  [%antithesis.always (Int.equal 1 1) "always true" { n : int = detail () }];
  [%antithesis.event "checkpoint" { n : int = detail () }];
  print_endline (Bool.to_string Antithesis.enabled);
  print_endline (Int.to_string !evaluated);
  [%expect
    {|
    false
    0
    |}]
;;
