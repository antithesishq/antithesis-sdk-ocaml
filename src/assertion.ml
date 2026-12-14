open! Stdlib
module String_set = Set.Make (String)

module Assert_type = struct
  type t = Raw.Assert.Type.t =
    | Always
    | Always_or_unreachable
    | Sometimes
    | Reachable
    | Unreachable

  let all = [ Always; Always_or_unreachable; Sometimes; Reachable; Unreachable ]

  let to_string = function
    | Always -> "always"
    | Always_or_unreachable -> "always-or-unreachable"
    | Sometimes -> "sometimes"
    | Reachable -> "reachable"
    | Unreachable -> "unreachable"
  ;;

  let of_string s =
    match List.find_opt (fun t -> String.equal (to_string t) s) all with
    | Some t -> t
    | None -> invalid_arg ("Antithesis.Assertion.Assert_type.of_string: " ^ s)
  ;;
end

type t = Raw.Assert.t =
  { location : Lexing.position
  ; mutable hit : bool
  ; assert_type : Raw.Assert.Type.t
  ; message : string
  ; condition : bool
  ; details : (string * Json.value) list
  ; emitted_true : bool Atomic.t
  ; emitted_false : bool Atomic.t
  }

(* Common emission helper used by every flavour of assertion below. The Antithesis
   test-property engine only considers whether an assertion has produced at least one
   [true] and/or at least one [false] evaluation, so emitting further evaluations with the
   same outcome is pure noise. We use [compare_and_set] on per-assertion atomic flags so
   that exactly one call per outcome wins the right to write, even under contention. *)
let emit_assertion_once base ~condition ~details =
  base.hit <- true;
  let already_emitted = if condition then base.emitted_true else base.emitted_false in
  if Atomic.compare_and_set already_emitted false true
  then Raw.Assert.write { base with condition; details }
;;

(* The details of a guidance assertion: the guidance's own, then the caller's. As in the
   Rust SDK, the guidance's win: a caller's detail with the same key is dropped. *)
let with_guidance_details guidance_details ~details =
  guidance_details
  @ List.filter
      (fun (key, _) ->
         not (List.exists (fun (key', _) -> String.equal key key') guidance_details))
      details
;;

let declare
      ?(catalog = true)
      ~(location : Lexing.position)
      ~(assert_type : Raw.Assert.Type.t)
      message
  =
  let assertion =
    { location
    ; hit = false
    ; assert_type
    ; message
    ; condition = false
    ; details = []
    ; emitted_true = Atomic.make false
    ; emitted_false = Atomic.make false
    }
  in
  if catalog then Raw.Assert.write assertion;
  assertion
;;

let run ?(details = []) (t : t) condition =
  if Raw.Writer.enabled then emit_assertion_once t ~condition ~details
;;

module Expert = struct
  let write ~location ~assert_type message ~hit ~condition =
    Raw.Assert.write
      { location
      ; hit
      ; assert_type
      ; message
      ; condition
      ; details = []
      ; emitted_true = Atomic.make false
      ; emitted_false = Atomic.make false
      }
  ;;

  let write_catalog_entry ~(location : Lexing.position) ~assert_type message =
    write ~location ~assert_type message ~hit:false ~condition:false
  ;;

  let write_evaluation ~(location : Lexing.position) ~assert_type message ~condition =
    write ~location ~assert_type message ~hit:true ~condition
  ;;
end

module Numeric = struct
  module Assert_type = struct
    type t =
      | Always
      | Sometimes

    let to_raw : t -> Assert_type.t = function
      | Always -> Always
      | Sometimes -> Sometimes
    ;;
  end

  module Operand_type = struct
    (* GADT witness for the operand type. Lets [run] stay polymorphic in the operand while
       the implementation specialises by kind for gap arithmetic and for emitting the
       correct [Raw.Guidance.Data.t] variant. *)
    type _ t =
      | Int : int t
      | Float : float t
  end

  module Condition = struct
    type t =
      | GT
      | GTE
      | LT
      | LTE

    module type Infix_comparisons = sig
      type t

      val ( > ) : t -> t -> bool
      val ( >= ) : t -> t -> bool
      val ( < ) : t -> t -> bool
      val ( <= ) : t -> t -> bool
    end

    let test (type a) t (a : a) (b : a) (module O : Infix_comparisons with type t = a) =
      let open O in
      match t with
      | GT -> a > b
      | GTE -> a >= b
      | LT -> a < b
      | LTE -> a <= b
    ;;
  end

  type 'a t =
    { base : Raw.Assert.t
    ; assert_type : Assert_type.t
    ; operand_type : 'a Operand_type.t
    ; condition : Condition.t
    ; best_gap : float option Atomic.t
      (** Single-cell atomic: an option box holding the most extreme signed gap observed so
          far. CAS on the box gives us the strictly-better filter without any real locking.

          The strictly-better filter is implemented over a single [float] "signed gap":
          positive means [left > right], negative means [left < right]. It's a [float]
          even for [int] operands because subtracting OCaml's 63-bit [int]s could overflow
          when they have opposite signs, and float precision is plenty for guidance, where
          the value is just a hint. *)
    }

  (** If [maximize] is true, fuzzing should push the gap [left - right] *up*; if
      false, *down*. *)
  let maximize t =
    match t.assert_type, t.condition with
    | Always, (GT | GTE) | Sometimes, (LT | LTE) -> false
    | Always, (LT | LTE) | Sometimes, (GT | GTE) -> true
  ;;

  let signed_gap (type a) (operand_type : a Operand_type.t) (left : a) (right : a) : float
    =
    match operand_type with
    | Int ->
      (* Going via float keeps the comparison total even when the integer subtraction
         would overflow. Loses precision past 2^53, which is fine for guidance. *)
      Float.of_int left -. Float.of_int right
    | Float -> left -. right
  ;;

  let data_of (type a) (operand_type : a Operand_type.t) ~(left : a) ~(right : a)
    : Raw.Guidance.Data.t
    =
    match operand_type with
    | Int -> Numeric_int { left; right }
    | Float -> Numeric_float { left; right }
  ;;

  let detail_of (type a) (operand_type : a Operand_type.t) (value : a) : Json.value =
    match operand_type with
    | Int -> Json.Serializer.int value
    | Float -> Json.Serializer.float value
  ;;

  let declare
        (type a)
        ?(catalog = true)
        ~(location : Lexing.position)
        ~assert_type
        ~(operand_type : a Operand_type.t)
        ~condition
        message
    : a t
    =
    let base : Raw.Assert.t =
      { location
      ; hit = false
      ; assert_type = Assert_type.to_raw assert_type
      ; message
      ; condition = false
      ; details = []
      ; emitted_true = Atomic.make false
      ; emitted_false = Atomic.make false
      }
    in
    let t = { base; assert_type; operand_type; condition; best_gap = Atomic.make None } in
    if catalog
    then (
      Raw.Assert.write t.base;
      Raw.Guidance.write
        { location = t.base.location
        ; message = t.base.message
        ; maximize = maximize t
        ; hit = false
        ; kind = Numeric
        ; data = None
        });
    t
  ;;

  let run (type a) ?(details = []) (t : a t) ~(left : a) ~(right : a) =
    if Raw.Writer.enabled
    then (
      let maximize = maximize t in
      let condition =
        let test = Condition.test t.condition left right in
        match t.operand_type with
        | Int ->
          test
            (module struct
              type t = int

              let ( > ) (a : t) b = a > b
              let ( >= ) (a : t) b = a >= b
              let ( < ) (a : t) b = a < b
              let ( <= ) (a : t) b = a <= b
            end)
        | Float ->
          test
            (module struct
              type t = float

              let ( > ) (a : t) b = a > b
              let ( >= ) (a : t) b = a >= b
              let ( < ) (a : t) b = a < b
              let ( <= ) (a : t) b = a <= b
            end)
      in
      let details_with_operands =
        let detail_of = detail_of t.operand_type in
        with_guidance_details
          [ "left", detail_of left; "right", detail_of right ]
          ~details
      in
      emit_assertion_once t.base ~condition ~details:details_with_operands;
      (* Strictly-better filter on guidance. CAS-loop over [best_gap]: we read the current
         option box, decide whether the new gap beats it, and only swap in if so. If another
         thread updated in between, we retry against the fresh value. We do the SDK write
         outside the loop so contention can't block writers.

         Antithesis can't steer toward NaN or an infinity, so, like the Rust SDK, we skip
         guidance for non-finite operands; they would otherwise also become a watermark
         that nothing can beat. *)
      let operands_are_finite =
        match t.operand_type with
        | Int -> true
        | Float -> Float.is_finite left && Float.is_finite right
      in
      let new_gap = signed_gap t.operand_type left right in
      let rec try_update () =
        let current = Atomic.get t.best_gap in
        let should_emit =
          match current with
          | None -> true
          | Some best ->
            let cmp = Float.compare new_gap best in
            if maximize then cmp > 0 else cmp < 0
        in
        if not should_emit
        then false
        else Atomic.compare_and_set t.best_gap current (Some new_gap) || try_update ()
      in
      if operands_are_finite && try_update ()
      then
        Raw.Guidance.write
          { location = t.base.location
          ; message = t.base.message
          ; maximize
          ; hit = true
          ; kind = Numeric
          ; data = Some (data_of t.operand_type ~left ~right)
          })
  ;;

  module Int = struct
    let always_greater_than =
      declare ~catalog:true ~assert_type:Always ~operand_type:Int ~condition:GT
    ;;

    let always_greater_than_or_equal_to =
      declare ~catalog:true ~assert_type:Always ~operand_type:Int ~condition:GTE
    ;;

    let always_less_than =
      declare ~catalog:true ~assert_type:Always ~operand_type:Int ~condition:LT
    ;;

    let always_less_than_or_equal_to =
      declare ~catalog:true ~assert_type:Always ~operand_type:Int ~condition:LTE
    ;;

    let sometimes_greater_than =
      declare ~catalog:true ~assert_type:Sometimes ~operand_type:Int ~condition:GT
    ;;

    let sometimes_greater_than_or_equal_to =
      declare ~catalog:true ~assert_type:Sometimes ~operand_type:Int ~condition:GTE
    ;;

    let sometimes_less_than =
      declare ~catalog:true ~assert_type:Sometimes ~operand_type:Int ~condition:LT
    ;;

    let sometimes_less_than_or_equal_to =
      declare ~catalog:true ~assert_type:Sometimes ~operand_type:Int ~condition:LTE
    ;;
  end

  module Float = struct
    let always_greater_than =
      declare ~catalog:true ~assert_type:Always ~operand_type:Float ~condition:GT
    ;;

    let always_greater_than_or_equal_to =
      declare ~catalog:true ~assert_type:Always ~operand_type:Float ~condition:GTE
    ;;

    let always_less_than =
      declare ~catalog:true ~assert_type:Always ~operand_type:Float ~condition:LT
    ;;

    let always_less_than_or_equal_to =
      declare ~catalog:true ~assert_type:Always ~operand_type:Float ~condition:LTE
    ;;

    let sometimes_greater_than =
      declare ~catalog:true ~assert_type:Sometimes ~operand_type:Float ~condition:GT
    ;;

    let sometimes_greater_than_or_equal_to =
      declare ~catalog:true ~assert_type:Sometimes ~operand_type:Float ~condition:GTE
    ;;

    let sometimes_less_than =
      declare ~catalog:true ~assert_type:Sometimes ~operand_type:Float ~condition:LT
    ;;

    let sometimes_less_than_or_equal_to =
      declare ~catalog:true ~assert_type:Sometimes ~operand_type:Float ~condition:LTE
    ;;
  end
end

module Boolean = struct
  (* Two flavours; only differ in the boolean condition (any vs all) and the maximize
     direction emitted to Antithesis. *)
  module Semantics = struct
    type t =
      | Sometimes_all (* condition = conjunction; maximize = true (want all-true) *)
      | Always_some (* condition = disjunction; maximize = false (want all-false) *)

    let assert_type : t -> Assert_type.t = function
      | Sometimes_all -> Sometimes
      | Always_some -> Always
    ;;

    let maximize = function
      | Sometimes_all -> true
      | Always_some -> false
    ;;

    (* "Strictly better" for booleans. Unlike the Rust SDK, which emits guidance on every
       evaluation, we keep a single best-so-far set of true-named-keys per assertion. For [Sometimes_all] (Want_all) better = strict superset; for
       [Always_some] (Want_none) better = strict subset.

       Trade-off: incomparable updates (e.g. [{a}] then [{b}] when wanting all-true) are
       dropped after the first, which means we may miss "lateral" exploration data. We
       accept this because (a) the typical assertion is small (<=5 named bools), (b)
       emitting fewer redundant guidance records is the stated goal, and (c) anything more
       complex (e.g. tracking the Pareto frontier of all incomparable-best sets)
       significantly complicates the per-call hot path. *)
    let strictly_better t ~new_keys ~best =
      match t with
      | Sometimes_all ->
        String_set.subset best new_keys && not (String_set.equal best new_keys)
      | Always_some ->
        String_set.subset new_keys best && not (String_set.equal new_keys best)
    ;;

    let eval t named_bools =
      match t with
      | Sometimes_all -> List.for_all snd named_bools
      | Always_some -> List.exists snd named_bools
    ;;
  end

  type t =
    { base : Raw.Assert.t
    ; semantics : Semantics.t
    ; best_true_keys : String_set.t option Atomic.t
      (* Single-cell atomic holding the most-extreme set of names mapped to [true] seen so
         far. Updated via CAS, like [Numeric.best_gap] above. *)
    }

  let declare ?(catalog = true) ~(location : Lexing.position) ~semantics message =
    let base : Raw.Assert.t =
      { location
      ; hit = false
      ; assert_type = Semantics.assert_type semantics
      ; message
      ; condition = false
      ; details = []
      ; emitted_true = Atomic.make false
      ; emitted_false = Atomic.make false
      }
    in
    let t = { base; semantics; best_true_keys = Atomic.make None } in
    if catalog
    then (
      Raw.Assert.write t.base;
      Raw.Guidance.write
        { location = t.base.location
        ; message = t.base.message
        ; maximize = Semantics.maximize t.semantics
        ; hit = false
        ; kind = Boolean
        ; data = None
        });
    t
  ;;

  let always_some = declare ~catalog:true ~semantics:Always_some
  let sometimes_all = declare ~catalog:true ~semantics:Sometimes_all

  let true_key_set named_bools =
    List.filter_map (fun (k, v) -> if v then Some k else None) named_bools
    |> String_set.of_list
  ;;

  let run ?(details = []) t named_bools =
    if Raw.Writer.enabled
    then (
      let condition = Semantics.eval t.semantics named_bools in
      let details_with_bools =
        with_guidance_details
          (List.map (fun (k, v) -> k, Json.Serializer.bool v) named_bools)
          ~details
      in
      emit_assertion_once t.base ~condition ~details:details_with_bools;
      let new_keys = true_key_set named_bools in
      let rec try_update () =
        let current = Atomic.get t.best_true_keys in
        let should_emit =
          match current with
          | None -> true
          | Some best -> Semantics.strictly_better t.semantics ~new_keys ~best
        in
        if not should_emit
        then false
        else
          Atomic.compare_and_set t.best_true_keys current (Some new_keys) || try_update ()
      in
      if try_update ()
      then
        Raw.Guidance.write
          { location = t.base.location
          ; message = t.base.message
          ; maximize = Semantics.maximize t.semantics
          ; hit = true
          ; kind = Boolean
          ; data = Some (Boolean named_bools)
          })
  ;;
end
