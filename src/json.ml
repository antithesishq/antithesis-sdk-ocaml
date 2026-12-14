open! Stdlib

module Serializer = struct
  type t = Buffer.t

  let null t = Buffer.add_string t "null"
  let bool b t = Buffer.add_string t (if b then "true" else "false")
  let number s t = Buffer.add_string t s
  let int i = number (Int.to_string i)

  (* The shortest of [%.15g], [%.16g] and [%.17g] that reads back to [f]; [%.17g] always
     does. A [.0] is added to integral values so they still read as floats. *)
  let float f t =
    match Float.classify_float f with
    | FP_nan | FP_infinite -> null t
    | FP_normal | FP_subnormal | FP_zero ->
      let s =
        let s = Printf.sprintf "%.15g" f in
        if Float.equal (float_of_string s) f
        then s
        else (
          let s = Printf.sprintf "%.16g" f in
          if Float.equal (float_of_string s) f then s else Printf.sprintf "%.17g" f)
      in
      number s t;
      if
        String.for_all
          (function
            | '0' .. '9' | '-' -> true
            | _ -> false)
          s
      then Buffer.add_string t ".0"
  ;;

  let escape_ascii t = function
    | '"' -> Buffer.add_string t {|\"|}
    | '\\' -> Buffer.add_string t {|\\|}
    | '\n' -> Buffer.add_string t {|\n|}
    | '\r' -> Buffer.add_string t {|\r|}
    | '\t' -> Buffer.add_string t {|\t|}
    | '\b' -> Buffer.add_string t {|\b|}
    | '\012' -> Buffer.add_string t {|\f|}
    | ('\000' .. '\031' | '\127') as c ->
      Buffer.add_string t (Printf.sprintf {|\u%04x|} (Char.code c))
    | c -> Buffer.add_char t c
  ;;

  (* JSON text must be UTF-8, so each invalid sequence in [s] becomes U+FFFD. *)
  let string s t =
    Buffer.add_char t '"';
    let rec loop i =
      if i < String.length s
      then (
        let decode = String.get_utf_8_uchar s i in
        let length = Uchar.utf_decode_length decode in
        if not (Uchar.utf_decode_is_valid decode)
        then Buffer.add_utf_8_uchar t Uchar.rep
        else if length = 1
        then escape_ascii t s.[i]
        else Buffer.add_substring t s i length;
        loop (i + length))
    in
    loop 0;
    Buffer.add_char t '"'
  ;;

  (* Writes a [','] before every item but the first. *)
  type items =
    { buffer : Buffer.t
    ; mutable first : bool
    }

  let separate items =
    if items.first then items.first <- false else Buffer.add_char items.buffer ','
  ;;

  type elements = items
  type fields = items

  let array f t =
    Buffer.add_char t '[';
    f { buffer = t; first = true };
    Buffer.add_char t ']'
  ;;

  let element value elements =
    separate elements;
    value elements.buffer
  ;;

  let object_ f t =
    Buffer.add_char t '{';
    f { buffer = t; first = true };
    Buffer.add_char t '}'
  ;;

  let field key value fields =
    separate fields;
    string key fields.buffer;
    Buffer.add_char fields.buffer ':';
    value fields.buffer
  ;;

  let to_string write x =
    let buffer = Buffer.create 256 in
    write x buffer;
    Buffer.contents buffer
  ;;
end

type value = Serializer.t -> unit

type t =
  [ `Null
  | `False
  | `True
  | `Number of string
  | `String of string
  | `Array of t list
  | `Object of (string * t) list
  ]

let rec serialize : t -> value = function
  | `Null -> Serializer.null
  | `False -> Serializer.bool false
  | `True -> Serializer.bool true
  | `Number n -> Serializer.number n
  | `String s -> Serializer.string s
  | `Array l ->
    Serializer.array (fun es ->
      List.iter (fun x -> Serializer.element (serialize x) es) l)
  | `Object fields ->
    Serializer.object_ (fun fs ->
      List.iter (fun (key, value) -> Serializer.field key (serialize value) fs) fields)
;;

(* Matching [Ppx_yojson_conv_lib]'s [yojson_of_*] primitives. *)
module Primitives = struct
  let json_of_unit () = Serializer.null
  let json_of_bool = Serializer.bool
  let json_of_string = Serializer.string
  let json_of_bytes b = Serializer.string (Bytes.to_string b)
  let json_of_char c = Serializer.string (String.make 1 c)
  let json_of_int = Serializer.int
  let json_of_float = Serializer.float
  let json_of_int32 i = Serializer.number (Int32.to_string i)
  let json_of_int64 i = Serializer.number (Int64.to_string i)
  let json_of_nativeint i = Serializer.number (Nativeint.to_string i)
  let json_of_ref json_of_a r t = json_of_a !r t
  let json_of_lazy_t json_of_a l t = json_of_a (Lazy.force l) t

  let json_of_option json_of_a = function
    | None -> Serializer.null
    | Some x -> json_of_a x
  ;;

  let json_of_list json_of_a l =
    Serializer.array (fun es ->
      List.iter (fun x -> Serializer.element (json_of_a x) es) l)
  ;;

  let json_of_array json_of_a a =
    Serializer.array (fun es ->
      Array.iter (fun x -> Serializer.element (json_of_a x) es) a)
  ;;
end
