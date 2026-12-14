open! Stdlib

module Writer : sig
  (** Whether anything the SDK writes goes anywhere: [ANTITHESIS_OUTPUT_DIR] or
      [ANTITHESIS_SDK_LOCAL_OUTPUT] was set to a non-empty value when the program started,
      and the output file could be opened. *)
  val enabled : bool

  (** Test-only hooks. *)
  module For_testing : sig
    (** Run [f], calling [on_emit] with every JSON line that the SDK would have written
        (via [Raw.Assert.write], [Raw.Guidance.write], etc.). *)
    val capture : (unit -> unit) -> on_emit:(string -> unit) -> unit
  end
end

module Assert : sig
  module Type : sig
    type t =
      | Always
      | Always_or_unreachable
      | Sometimes
      | Reachable
      | Unreachable
  end

  type t =
    { location : Lexing.position
    ; mutable hit : bool
    ; assert_type : Type.t
    ; message : string
    ; condition : bool
    ; details : (string * Json.value) list
    ; emitted_true : bool Atomic.t
    ; emitted_false : bool Atomic.t
    }

  val write : t -> unit
end

module Setup_complete : sig
  type t = { details : (string * Json.value) list option }

  val write : t -> unit
end

module Custom_event : sig
  type t =
    { event_name : string
    ; data : (string * Json.value) list
    }

  val write : t -> unit
end

(** Antithesis "guidance" record, written alongside an [Assert.t]. Guidance is a hint to
    the platform about which traces are worth exploring further: [Numeric] guidance
    reports a [(left, right)] pair so Antithesis can try to maximise or minimise the gap;
    [Boolean] guidance reports a dictionary of named booleans so Antithesis can try to
    drive them all-true or all-false. *)
module Guidance : sig
  module Kind : sig
    type t =
      | Numeric
      | Boolean
  end

  module Data : sig
    type t =
      | Numeric_int of
          { left : int
          ; right : int
          }
      | Numeric_float of
          { left : float
          ; right : float
          }
      | Boolean of (string * bool) list
  end

  type t =
    { location : Lexing.position
    ; message : string
    ; maximize : bool
    ; hit : bool
    ; kind : Kind.t
    ; data : Data.t option
      (** [None] for catalog entries (where [hit = false]); [Some] otherwise. The kind of
          [data], when present, must agree with [kind]. *)
    }

  val write : t -> unit
end
