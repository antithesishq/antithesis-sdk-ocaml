open! Stdlib
module Raw = Antithesis.Private.Raw

(* Prints the record [write] writes, pretty-printed. *)
let print_written write t =
  Raw.Writer.For_testing.capture
    (fun () -> write t)
    ~on_emit:(fun line ->
      Yojson.Safe.from_string line |> Yojson.Safe.pretty_to_string |> print_endline)
;;

module _ = struct
  open Raw.Assert

  let%expect_test "declaration" =
    let assertion =
      { location =
          { pos_fname = "lib/antithesis/src/assertion.ml"
          ; pos_lnum = 79
          ; pos_cnum = 1744
          ; pos_bol = 1725
          }
      ; hit = false
      ; assert_type = Sometimes
      ; message = "test assertion"
      ; condition = false
      ; details = []
      ; emitted_true = Atomic.make false
      ; emitted_false = Atomic.make false
      }
    in
    print_written write assertion;
    [%expect
      {|
      {
        "antithesis_assert": {
          "hit": false,
          "must_hit": true,
          "assert_type": "sometimes",
          "display_type": "Sometimes",
          "message": "test assertion",
          "condition": false,
          "id": "test assertion",
          "location": {
            "class": "",
            "function": "",
            "file": "lib/antithesis/src/assertion.ml",
            "begin_line": 79,
            "begin_column": 20
          }
        }
      }
      |}]
  ;;
end

module _ = struct
  open Raw.Guidance

  let%expect_test "numeric guidance hit" =
    let location : Lexing.position =
      { pos_fname = "lib/antithesis/src/assertion.ml"
      ; pos_lnum = 100
      ; pos_cnum = 0
      ; pos_bol = 0
      }
    in
    let t =
      { location
      ; message = "left > right"
      ; maximize = true
      ; hit = true
      ; kind = Numeric
      ; data = Some (Numeric_int { left = 7; right = 3 })
      }
    in
    print_written write t;
    [%expect
      {|
      {
        "antithesis_guidance": {
          "guidance_data": { "left": 7, "right": 3 },
          "guidance_type": "numeric",
          "message": "left > right",
          "id": "left > right",
          "location": {
            "class": "",
            "function": "",
            "file": "lib/antithesis/src/assertion.ml",
            "begin_line": 100,
            "begin_column": 1
          },
          "maximize": true,
          "hit": true
        }
      }
      |}]
  ;;

  let%expect_test "boolean guidance catalog (hit=false, so we omit guidance_data)" =
    let location : Lexing.position =
      { pos_fname = "lib/antithesis/src/assertion.ml"
      ; pos_lnum = 200
      ; pos_cnum = 0
      ; pos_bol = 0
      }
    in
    let t =
      { location
      ; message = "all named bools eventually true"
      ; maximize = true
      ; hit = false
      ; kind = Boolean
      ; data = None
      }
    in
    print_written write t;
    [%expect
      {|
      {
        "antithesis_guidance": {
          "guidance_type": "boolean",
          "message": "all named bools eventually true",
          "id": "all named bools eventually true",
          "location": {
            "class": "",
            "function": "",
            "file": "lib/antithesis/src/assertion.ml",
            "begin_line": 200,
            "begin_column": 1
          },
          "maximize": true,
          "hit": false
        }
      }
      |}]
  ;;
end

let%expect_test "lifecycle" =
  let print f = Raw.Writer.For_testing.capture f ~on_emit:print_endline in
  print (fun () -> Antithesis.Lifecycle.setup_complete ());
  print (fun () ->
    Antithesis.Lifecycle.setup_complete
      ~details:[ "n", Antithesis.Json.Primitives.json_of_int 1 ]
      ());
  print (fun () -> Antithesis.Lifecycle.send_event ~event_name:"empty" ~data:[]);
  print (fun () ->
    Antithesis.Lifecycle.send_event
      ~event_name:"event"
      ~data:[ "n", Antithesis.Json.Primitives.json_of_int 1 ]);
  [%expect
    {|
    {"antithesis_setup":{"status":"complete"}}
    {"antithesis_setup":{"status":"complete","details":{"n":1}}}
    {"empty":{}}
    {"event":{"n":1}}
    |}]
;;
