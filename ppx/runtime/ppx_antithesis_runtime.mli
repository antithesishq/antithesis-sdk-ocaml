(** Assertions and guidance can be left out of the Antithesis catalog based on the path of
    the source file they're declared in (relative to the repo root), so that assertions
    that can't be reached in a given test aren't reported as never hit. They're still
    emitted if they are hit. Each of these environment variables holds comma-separated
    path prefixes:

    - [ANTITHESIS_CATALOG_INCLUDE]: only files starting with one of these are catalogued
    - [ANTITHESIS_CATALOG_EXCLUDE]: files starting with one of these aren't catalogued

    Both can be set at once, in which case a file must satisfy both. An unset or empty
    variable doesn't filter anything. The variables are read once, when the first
    assertion is declared. *)

(** [Antithesis.enabled]. Every expanded site is wrapped in [if enabled then ...], so
    conditions and details are only evaluated when the output goes somewhere. *)
val enabled : bool

module Assert : sig
  module Assert_type := Antithesis.Assertion.Assert_type

  type t := Antithesis.Assertion.t

  val declare : location:Lexing.position -> assert_type:Assert_type.t -> string -> t
  val run : t -> details:(string * Antithesis.Json.value) list -> bool -> unit
end

module Lifecycle : sig
  val setup_complete : details:(string * Antithesis.Json.value) list -> unit

  val send_event
    :  event_name:string
    -> details:(string * Antithesis.Json.value) list
    -> unit
end

module Guidance : sig
  module Numeric : sig
    module Assert_type := Antithesis.Assertion.Numeric.Assert_type
    module Operand_type := Antithesis.Assertion.Numeric.Operand_type
    module Condition := Antithesis.Assertion.Numeric.Condition

    type 'a t := 'a Antithesis.Assertion.Numeric.t

    val declare
      :  location:Lexing.position
      -> assert_type:Assert_type.t
      -> operand_type:'a Operand_type.t
      -> condition:Condition.t
      -> string
      -> 'a t

    val run
      :  'a t
      -> details:(string * Antithesis.Json.value) list
      -> left:'a
      -> right:'a
      -> unit
  end

  module Boolean : sig
    module Semantics := Antithesis.Assertion.Boolean.Semantics

    type t := Antithesis.Assertion.Boolean.t

    val declare : location:Lexing.position -> semantics:Semantics.t -> string -> t

    val run
      :  t
      -> details:(string * Antithesis.Json.value) list
      -> (string * bool) list
      -> unit
  end
end
