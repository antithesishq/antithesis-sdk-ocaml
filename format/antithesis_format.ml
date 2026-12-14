(** Formats for [ppx_antithesis] detail arguments.

    A detail [(x : t)] under format [f] expands to
    {[
    Antithesis_format.F.serialize
      ((let open! Antithesis_format.F.Primitives in
        [%f_of: t])
         x)
    ]}
    so [Antithesis_format] is looked up in scope where the detail is written. To add or
    override a format, shadow it:
    {[
      module Antithesis_format = struct
        include Antithesis_format

        module Mine = struct
          module Primitives = struct end

          let serialize x = ...
        end
      end
    ]}

    For the default format, [json], [ppx_antithesis] builds the converter itself (e.g.
    [json_of_list json_of_int]) rather than leaving a [[%json_of: t]] node, and
    [Json.serialize] is the identity.

    [Json] is always present. [Yojson], [Jsonaf] and [Sexp] are only present when
    [yojson] and [ppx_yojson_conv_lib], [jsonaf], and [sexplib0] are installed,
    respectively. *)

(** What a format module provides. *)
module type S = sig
  (** The value [[%f_of: t]] produces. *)
  type t

  (** Opened around [[%f_of: t]], to bring converters for primitive types into scope. *)
  module Primitives : sig end

  val serialize : t -> Antithesis.Json.value
end

(** [fields (module F) l] serializes each field's value with [F], for passing hand-built
    details or event data to [Antithesis.Assertion] or [Antithesis.Lifecycle]:
    {[
    fields (module Antithesis_format.Jsonaf) [ "n", [%jsonaf_of: int] n ]
    ]} *)
let fields (type a) (module F : S with type t = a) (fields : (string * a) list) =
  List.map (fun (key, x) -> key, F.serialize x) fields
;;

include Format_json
include Format_yojson
include Format_jsonaf
include Format_sexp
