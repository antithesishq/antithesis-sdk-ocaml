open Antithesis.Assertion
module Raw = Antithesis.Private.Raw

(* Behaviour tests for the strictly-better filter. Each test pulls just the
   [antithesis_guidance] lines out of the captured output and prints them in order. The
   assertion lines (already covered by [test_raw.ml]) are filtered out for
   focus. *)
let test_location : Lexing.position =
  { pos_fname = "test.ml"; pos_lnum = 1; pos_bol = 0; pos_cnum = 0 }
;;

let print_guidance line =
  match Yojson.Safe.Util.member "antithesis_guidance" (Yojson.Safe.from_string line) with
  | `Null -> ()
  | guidance ->
    (match Yojson.Safe.Util.member "guidance_data" guidance with
     | `Null -> ()
     | data -> print_endline (Yojson.Safe.pretty_to_string data))
;;

let%expect_test "Numeric.Int.always_greater_than only emits strictly-better gaps" =
  let assertion =
    Numeric.Int.always_greater_than ~location:test_location "left should exceed right"
  in
  Raw.Writer.For_testing.capture ~on_emit:print_guidance
  @@ fun () ->
  Numeric.run assertion ~left:10 ~right:0;
  (* gap=10 *)
  [%expect {| { "left": 10, "right": 0 } |}];
  Numeric.run assertion ~left:5 ~right:0;
  (* gap=5 -- strictly less than best, emit *)
  [%expect {| { "left": 5, "right": 0 } |}];
  Numeric.run assertion ~left:5 ~right:0;
  (* gap=5 again -- not strict, skip *)
  [%expect {| |}];
  Numeric.run assertion ~left:1 ~right:5;
  (* gap=-4 -- strictly less, emit *)
  [%expect {| { "left": 1, "right": 5 } |}];
  Numeric.run assertion ~left:0 ~right:0;
  (* gap=0 -- not strict, skip *) [%expect {| |}];
  [%expect {| |}]
;;

let%expect_test "Boolean.sometimes_all only emits strict-superset gains" =
  let assertion =
    Boolean.sometimes_all ~location:test_location "all flags should eventually be true"
  in
  Raw.Writer.For_testing.capture ~on_emit:print_guidance
  @@ fun () ->
  Boolean.run assertion [ "a", false; "b", false; "c", false ];
  (* {} *)
  [%expect {| { "a": false, "b": false, "c": false } |}];
  Boolean.run assertion [ "a", true; "b", false; "c", false ];
  (* {a} *)
  [%expect {| { "a": true, "b": false, "c": false } |}];
  Boolean.run assertion [ "a", true; "b", false; "c", false ];
  (* {a} -- equal, skip *)
  [%expect {| |}];
  Boolean.run assertion [ "a", true; "b", true; "c", false ];
  (* {a,b} -- strict superset, emit *)
  [%expect {| { "a": true, "b": true, "c": false } |}];
  Boolean.run assertion [ "a", false; "b", false; "c", true ];
  (* {c} -- incomparable, skip *)
  [%expect {| |}];
  Boolean.run assertion [ "a", true; "b", true; "c", true ];
  (* {a,b,c} -- strict superset, emit *)
  [%expect {| { "a": true, "b": true, "c": true } |}];
  [%expect {| |}]
;;

let%expect_test "Numeric guidance skips non-finite operands" =
  let assertion =
    Numeric.Float.always_greater_than ~location:test_location "non-finite operands"
  in
  Raw.Writer.For_testing.capture ~on_emit:print_guidance
  @@ fun () ->
  Numeric.run assertion ~left:Float.nan ~right:1.0;
  Numeric.run assertion ~left:Float.infinity ~right:1.0;
  [%expect {| |}];
  (* NaN didn't become the watermark, so this is still the best gap so far. *)
  Numeric.run assertion ~left:5.0 ~right:1.0;
  [%expect {| { "left": 5.0, "right": 1.0 } |}]
;;

(* Prints the details of each assertion evaluation. *)
let print_details line =
  match Yojson.Safe.Util.member "antithesis_assert" (Yojson.Safe.from_string line) with
  | `Null -> ()
  | assertion ->
    (match Yojson.Safe.Util.member "details" assertion with
     | `Null -> ()
     | details -> print_endline (Yojson.Safe.to_string details))
;;

let%expect_test "guidance details shadow the caller's" =
  let numeric = Numeric.Int.always_greater_than ~location:test_location "shadowed" in
  let boolean = Boolean.sometimes_all ~location:test_location "shadowed bools" in
  Raw.Writer.For_testing.capture ~on_emit:print_details
  @@ fun () ->
  Numeric.run
    numeric
    ~details:
      Antithesis.Json.Primitives.[ "left", json_of_string "mine"; "other", json_of_int 3 ]
    ~left:1
    ~right:0;
  Boolean.run
    boolean
    ~details:
      Antithesis.Json.Primitives.[ "a", json_of_string "mine"; "other", json_of_int 3 ]
    [ "a", true; "b", false ];
  [%expect
    {|
    {"left":1,"right":0,"other":3}
    {"a":true,"b":false,"other":3}
    |}]
;;
