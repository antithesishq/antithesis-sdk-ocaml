open! Ppxlib

(** Walks the structure, replacing [%antithesis.X ...] extension nodes with calls into the
    runtime, and prepending top-level declarations registering each unique assertion.

    Each assertion site becomes:
    - One generated assertion value at the top of the file.
    - An inline call referencing that value directly. *)
module Format : sig
  (** Sets the format used for details without a format attribute. Raises
      [Arg.Bad] if [name] isn't a lowercase identifier. *)
  val set_default : string -> unit
end

module Site_wrapper : sig
  (** Wraps every expanded site (assertions, guidance, events and setup_complete) in
      [[%name ...]], to be expanded by a later ppx. Raises [Arg.Bad] if [name] is empty.
  *)
  val set : string -> unit
end

module File_name : sig
  (** Sets a function applied to the file name of every location the rewriter emits.
      Dune already passes names relative to the workspace root, so dune builds don't need
      this; it's for build systems that pass names relative to each directory. *)
  val set_transform : (string -> string) -> unit
end

val driver : Expansion_context.Base.t -> structure_item list -> structure_item list
