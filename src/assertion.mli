module Assert_type : sig
  type t =
    | Always
    | Always_or_unreachable
    | Sometimes
    | Reachable
    | Unreachable

  val all : t list

  (** Kebab-case, e.g. ["always-or-unreachable"]. *)
  val to_string : t -> string

  (** Inverse of [to_string]. Raises on unknown strings. *)
  val of_string : string -> t
end

type t

(** Every [declare] emits a catalog entry for the assertion unless [catalog] is false
    (default: true). Antithesis reports catalogued assertions that are never hit, so this
    lets callers skip assertions that can't be reached in a given test, while still
    reporting them if they are. *)
val declare
  :  ?catalog:bool
  -> location:Lexing.position
  -> assert_type:Assert_type.t
  -> string
  -> t

val run : ?details:(string * Json.value) list -> t -> bool -> unit

(** Numeric assertions that compare two operands. Equivalent to a plain
    [Always]/[Sometimes] assertion of the corresponding boolean condition, plus an
    [antithesis_guidance] hint that lets Antithesis steer fuzzing toward inputs that move
    the gap [left - right] toward a counter-example.

    Each numeric assertion owns its own gap-tracking state so that, at runtime, only
    [(left, right)] pairs whose signed gap is *strictly* better than every previous one
    cause a guidance record to be emitted. Guidance is skipped when either operand is NaN
    or infinite. The catalog entry is emitted when registered, unless [catalog] is false.

    The assertion's details are [left] and [right], then the caller's [details]; a
    caller's detail named [left] or [right] is dropped. *)
module Numeric : sig
  module Assert_type : sig
    type t =
      | Always
      | Sometimes
  end

  module Operand_type : sig
    type _ t =
      | Int : int t
      | Float : float t
  end

  module Condition : sig
    type t =
      | GT
      | GTE
      | LT
      | LTE
  end

  type 'a t

  module Int : sig
    val always_greater_than : location:Lexing.position -> string -> int t
    val always_greater_than_or_equal_to : location:Lexing.position -> string -> int t
    val always_less_than : location:Lexing.position -> string -> int t
    val always_less_than_or_equal_to : location:Lexing.position -> string -> int t
    val sometimes_greater_than : location:Lexing.position -> string -> int t
    val sometimes_greater_than_or_equal_to : location:Lexing.position -> string -> int t
    val sometimes_less_than : location:Lexing.position -> string -> int t
    val sometimes_less_than_or_equal_to : location:Lexing.position -> string -> int t
  end

  module Float : sig
    val always_greater_than : location:Lexing.position -> string -> float t
    val always_greater_than_or_equal_to : location:Lexing.position -> string -> float t
    val always_less_than : location:Lexing.position -> string -> float t
    val always_less_than_or_equal_to : location:Lexing.position -> string -> float t
    val sometimes_greater_than : location:Lexing.position -> string -> float t
    val sometimes_greater_than_or_equal_to : location:Lexing.position -> string -> float t
    val sometimes_less_than : location:Lexing.position -> string -> float t
    val sometimes_less_than_or_equal_to : location:Lexing.position -> string -> float t
  end

  val declare
    :  ?catalog:bool
    -> location:Lexing.position
    -> assert_type:Assert_type.t
    -> operand_type:'a Operand_type.t
    -> condition:Condition.t
    -> string
    -> 'a t

  val run : ?details:(string * Json.value) list -> 'a t -> left:'a -> right:'a -> unit
end

(** Boolean assertions over a list of named booleans.

    [always_some]: equivalent to
    [Always (named_bools.(0).snd || named_bools.(1).snd || ...)]; the guidance steers
    fuzzing toward making *fewer* of the bools true (a counter-example).

    [sometimes_all]: equivalent to
    [Sometimes (named_bools.(0).snd && named_bools.(1).snd && ...)]; the guidance steers
    fuzzing toward making *more* of the bools true.

    Guidance is only emitted when the set of names mapped to [true] improves strictly on
    the best seen so far: a strict superset for [sometimes_all], a strict subset for
    [always_some]. Sets that are neither are dropped.

    The assertion's details are the named bools, then the caller's [details]; a caller's
    detail with the same name as one of the bools is dropped. *)
module Boolean : sig
  module Semantics : sig
    type t =
      | Sometimes_all
      | Always_some
  end

  type t

  val always_some : location:Lexing.position -> string -> t
  val sometimes_all : location:Lexing.position -> string -> t

  val declare
    :  ?catalog:bool
    -> location:Lexing.position
    -> semantics:Semantics.t
    -> string
    -> t

  val run : ?details:(string * Json.value) list -> t -> (string * bool) list -> unit
end

(** Writes single assertion records with none of the once-per-outcome deduplication that
    [declare] and [run] do in-process, for callers that keep that state themselves, e.g.
    a tool that runs once per evaluation and so can't keep it in memory. *)
module Expert : sig
  val write_catalog_entry
    :  location:Lexing.position
    -> assert_type:Assert_type.t
    -> string
    -> unit

  val write_evaluation
    :  location:Lexing.position
    -> assert_type:Assert_type.t
    -> string
    -> condition:bool
    -> unit
end
