module Json = Antithesis.Json
open Json.Primitives

let object_ fields =
  Json.Serializer.object_ (fun fs ->
    List.iter (fun (key, value) -> Json.Serializer.field key value fs) fields)
;;

let print value = print_endline (Json.Serializer.to_string Fun.id value)

let%expect_test "strings are escaped" =
  print (json_of_string "quote \" backslash \\ newline \n tab \t nul \000 del \127 é");
  [%expect {| "quote \" backslash \\ newline \n tab \t nul \u0000 del \u007f é" |}]
;;

let%expect_test "floats round-trip, and non-finite floats are null" =
  print
    (json_of_list
       json_of_float
       [ 0.1
       ; 1.0
       ; -0.0
       ; 100.
       ; 1e300
       ; 5e-324
       ; Float.pi
       ; 0.1 +. 0.2
       ; Float.nan
       ; Float.infinity
       ; Float.neg_infinity
       ]);
  [%expect
    {| [0.1,1.0,-0.0,100.0,1e+300,4.94065645841247e-324,3.141592653589793,0.30000000000000004,null,null,null] |}]
;;

let%expect_test "nested values" =
  print
    (object_
       [ "null", json_of_unit ()
       ; "bool", json_of_bool true
       ; "int", json_of_int (-42)
       ; "literal", Json.Serializer.number "12345678901234567890"
       ; "list", json_of_list json_of_int [ 1; 2 ]
       ; "obj", object_ [ "empty", json_of_list json_of_int [] ]
       ]);
  [%expect
    {| {"null":null,"bool":true,"int":-42,"literal":12345678901234567890,"list":[1,2],"obj":{"empty":[]}} |}]
;;

let%expect_test "primitive converters" =
  print
    (object_
       [ "unit", json_of_unit ()
       ; "bytes", json_of_bytes (Bytes.of_string "b")
       ; "char", json_of_char 'c'
       ; "int32", json_of_int32 Int32.min_int
       ; "int64", json_of_int64 Int64.max_int
       ; "nativeint", json_of_nativeint 7n
       ; "ref", json_of_ref json_of_int (ref 1)
       ; "lazy", json_of_lazy_t json_of_string (lazy "forced")
       ; "none", json_of_option json_of_int None
       ; "some", json_of_option json_of_int (Some 2)
       ; "array", json_of_array json_of_bool [| true; false |]
       ]);
  [%expect
    {| {"unit":null,"bytes":"b","char":"c","int32":-2147483648,"int64":9223372036854775807,"nativeint":7,"ref":1,"lazy":"forced","none":null,"some":2,"array":[true,false]} |}]
;;

let%expect_test "invalid UTF-8 is replaced with U+FFFD" =
  print (json_of_string "ok \xff \xe2\x82 \xe2\x82\xac \xc3");
  print (json_of_bytes (Bytes.of_string "\x80"));
  print (json_of_char '\xe9');
  [%expect
    {|
    "ok � � € �"
    "�"
    "�"
    |}]
;;

let%expect_test "serialize" =
  print
    (Json.serialize
       (`Object
           [ "null", `Null
           ; "bools", `Array [ `True; `False ]
           ; "number", `Number "1e3"
           ; "string", `String "a\"b"
           ]));
  [%expect {| {"null":null,"bools":[true,false],"number":1e3,"string":"a\"b"} |}]
;;
