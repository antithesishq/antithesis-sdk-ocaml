(** A minimal JSON writer.

    A [value] is a function that writes one JSON value into a [Serializer.t]. Values are
    only run when the SDK actually writes a record, so building one is cheap and any work
    it captures is deferred until then.

    To pass a tree from a JSON library, convert it with the matching
    [Antithesis_format.<Library>.serialize] (from [antithesis.format]), or write your own
    walker over [Serializer]. *)

module Serializer : sig
  type t

  (** Each of these writes exactly one JSON value. *)

  val null : t -> unit
  val bool : bool -> t -> unit

  (** Writes [s] verbatim. [s] must be a valid JSON number. *)
  val number : string -> t -> unit

  val int : int -> t -> unit

  (** Finite floats are written so they read back to the same value. NaN and the
      infinities, which JSON can't represent, are written as [null]. *)
  val float : float -> t -> unit

  (** Writes [s] as a JSON string. JSON text must be UTF-8, so each invalid UTF-8
      sequence in [s] is written as U+FFFD. *)
  val string : string -> t -> unit

  (** The elements of an array being written. *)
  type elements

  (** The fields of an object being written. *)
  type fields

  (** [array f] writes an array whose elements are those [f] writes with [element]. *)
  val array : (elements -> unit) -> t -> unit

  val element : (t -> unit) -> elements -> unit

  (** [object_ f] writes an object whose fields are those [f] writes with [field]. *)
  val object_ : (fields -> unit) -> t -> unit

  val field : string -> (t -> unit) -> fields -> unit

  (** [to_string write x] runs [write x] on a fresh serializer and returns the text it
      wrote. *)
  val to_string : ('a -> t -> unit) -> 'a -> string
end

(** A JSON value. It must write exactly one value into the serializer it's given. *)
type value = Serializer.t -> unit

(** A JSON value as data, the same type as [Jsonaf.t]. [`Number] holds the number's text,
    which must be a valid JSON number. *)
type t =
  [ `Null
  | `False
  | `True
  | `Number of string
  | `String of string
  | `Array of t list
  | `Object of (string * t) list
  ]

val serialize : t -> value

(** Converters for the standard library's types, under the names [ppx_antithesis]'s
    default [json] format uses: a detail [(x : int list)] is converted with
    [json_of_list json_of_int]. They match [Ppx_yojson_conv_lib]'s [yojson_of_*]
    primitives. Give your own types a [json_of_t : t -> Antithesis.Json.value]. *)
module Primitives : sig
  (** [null] *)
  val json_of_unit : unit -> value

  val json_of_bool : bool -> value
  val json_of_string : string -> value

  (** A JSON string, like [json_of_string]. *)
  val json_of_bytes : bytes -> value

  (** A one-character string. *)
  val json_of_char : char -> value

  val json_of_int : int -> value
  val json_of_float : float -> value
  val json_of_int32 : int32 -> value
  val json_of_int64 : int64 -> value
  val json_of_nativeint : nativeint -> value

  (** The reference's contents when the value is written. *)
  val json_of_ref : ('a -> value) -> 'a ref -> value

  (** Forced when the value is written. *)
  val json_of_lazy_t : ('a -> value) -> 'a lazy_t -> value

  (** [None] is [null]. *)
  val json_of_option : ('a -> value) -> 'a option -> value

  val json_of_list : ('a -> value) -> 'a list -> value
  val json_of_array : ('a -> value) -> 'a array -> value
end
