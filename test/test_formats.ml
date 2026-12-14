open Ppx_yojson_conv_lib.Yojson_conv.Primitives
open Sexplib0.Sexp_conv

(* Prints the data of each event written while [f] runs. *)
let print_details f =
  Antithesis.Private.Raw.Writer.For_testing.capture f ~on_emit:(fun line ->
    match Yojson.Safe.from_string line with
    | `Assoc [ ("checkpoint", data) ] -> print_endline (Yojson.Safe.to_string data)
    | _ -> ())
;;

type payload =
  { count : int
  ; label : string
  }
[@@deriving yojson_of, sexp_of]

let json_of_payload payload =
  Antithesis_format.Yojson.serialize (yojson_of_payload payload)
;;

module Id = struct
  type t = int

  let json_of_t : t -> Antithesis.Json.value = Antithesis.Json.Primitives.json_of_int
end

let payload = { count = 2; label = "two" }

let%expect_test "json is the default format" =
  print_details (fun () ->
    [%antithesis.event
      "checkpoint"
        { payload : payload
        ; n : int = 1
        ; pair : int * string = 1, "one"
        ; point : x:int * y:string = ~x:1, ~y:"one"
        ; nested : float option list = [ Some 1.5; None ]
        ; id : Id.t = 7
        }]);
  [%expect
    {| {"payload":{"count":2,"label":"two"},"n":1,"pair":[1,"one"],"point":{"x":1,"y":"one"},"nested":[1.5,null],"id":7} |}]
;;

let%expect_test "[@yojson] picks the yojson format" =
  print_details (fun () ->
    [%antithesis.event
      "checkpoint" { payload : (payload[@yojson]); n : int = (1 [@yojson]) }]);
  [%expect {| {"payload":{"count":2,"label":"two"},"n":1} |}]
;;

let%expect_test "[@json] picks the json format" =
  print_details (fun () ->
    ([%antithesis.event "checkpoint" { n : (int[@json]) = 1; s : int = 1 }] [@sexp]));
  [%expect {| {"n":1,"s":"1"} |}]
;;

let%expect_test "a site attribute picks the format for every detail" =
  print_details (fun () ->
    ([%antithesis.event "checkpoint" { payload : payload; n : int = 1 }] [@sexp]));
  [%expect {| {"payload":[["count","2"],["label","two"]],"n":"1"} |}]
;;

let%expect_test "a record attribute picks the format for every detail" =
  print_details (fun () ->
    [%antithesis.event "checkpoint" { payload : payload; n : int = 1 } [@sexp]]);
  [%expect {| {"payload":[["count","2"],["label","two"]],"n":"1"} |}]
;;

let%expect_test "a detail attribute wins over the record's, which wins over the site's" =
  print_details (fun () ->
    ([%antithesis.event
       "checkpoint"
         { payload : (payload[@json]); n : int = 1; s : string = "s" } [@yojson]]
    [@sexp]));
  [%expect {| {"payload":{"count":2,"label":"two"},"n":1,"s":"s"} |}]
;;

let%expect_test "[@antithesis.format] names a format" =
  print_details (fun () ->
    [%antithesis.event
      "checkpoint" { payload : (payload[@antithesis.format sexp]); n : int = 1 }]);
  [%expect {| {"payload":[["count","2"],["label","two"]],"n":1} |}]
;;

let%expect_test "formats are looked up in scope, so they can be overridden" =
  let module Antithesis_format = struct
    include Antithesis_format

    (* Sexps rendered as their usual text, rather than as nested arrays. *)
    module Sexp = struct
      include Sexp

      let serialize sexp =
        Antithesis.Json.serialize (`String (Sexplib0.Sexp.to_string sexp))
      ;;
    end
  end
  in
  print_details (fun () ->
    ([%antithesis.event "checkpoint" { payload : payload; n : int = 1 }] [@sexp]));
  [%expect {| {"payload":"((count 2)(label two))","n":"1"} |}]
;;

let%expect_test "details are converted at the call site, and written only when needed" =
  let conversions = ref 0 in
  let writes = ref 0 in
  let module Antithesis_format = struct
    include Antithesis_format

    module Json = struct
      include Json

      let serialize json =
        incr conversions;
        fun s ->
          incr writes;
          serialize json s
      ;;
    end
  end
  in
  (* An assertion is written once per outcome, so the second run converts its detail but
     writes nothing. *)
  let check () = [%antithesis.always (Int.equal 1 1) "same outcome" { n : int = 1 }] in
  Antithesis.Private.Raw.Writer.For_testing.capture
    (fun () ->
       check ();
       check ())
    ~on_emit:ignore;
  Printf.printf "conversions: %d, writes: %d\n" !conversions !writes;
  [%expect {| conversions: 2, writes: 1 |}]
;;

let%expect_test "fields serializes hand-built values in a format" =
  print_details (fun () ->
    Antithesis.Lifecycle.send_event
      ~event_name:"checkpoint"
      ~data:
        (Antithesis_format.fields
           (module Antithesis_format.Sexp)
           [ "payload", [%sexp_of: payload] payload; "n", [%sexp_of: int] 1 ]
         @ Antithesis_format.fields
             (module Antithesis_format.Yojson)
             [ "label", [%yojson_of: string] "two" ]));
  [%expect {| {"payload":[["count","2"],["label","two"]],"n":"1","label":"two"} |}]
;;
