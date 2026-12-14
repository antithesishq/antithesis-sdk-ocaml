(** Compatibility shim over the parts of ppxlib's AST that differ between OCaml and
    OxCaml. The [.ml] is chosen by a rule in [dune] based on the compiler. *)

open Ppxlib

(** [type_constraint e] is [Some (inner, ty)] if [e] is [(inner : ty)]. On OxCaml, a
    constraint may carry modes instead of a type; those are [None]. *)
val type_constraint : expression -> (expression * core_type) option

(** [tuple_types ty] is [Some components] if [ty] is a tuple type, each component with its
    label if it has one ([~x:int * string] gives [[ Some "x", int; None, string ]]). *)
val tuple_types : core_type -> (string option * core_type) list option

(** [ppat_tuple ~loc components] is the closed tuple pattern with these components and
    labels. *)
val ppat_tuple : loc:location -> (string option * pattern) list -> pattern
