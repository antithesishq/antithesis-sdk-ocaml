(** A source of randomness backed by [getrandom(2)] on Linux. This is the recommended way of
    getting randomness inside an Antithesis test, as it is not seeded and can be
    manipulated deterministically during execution.

    On Linux, each call draws afresh from [getrandom(2)], so use values straight away: don't keep
    them for later, or use them to seed a pseudo-random generator, or Antithesis can't
    vary them when it branches the simulation. *)

(** Returns [n] random bytes. *)
val bytes : int -> bytes

(** Returns a random integer in the range [\[0, n)], uniformly. [n] must be positive. *)
val int : int -> int

(** Returns a random float in the range [\[0.0, n)]. [n] must be positive and finite. *)
val float : float -> float

(** Returns a random element from the given list, which must not be empty. *)
val choice : 'a list -> 'a
