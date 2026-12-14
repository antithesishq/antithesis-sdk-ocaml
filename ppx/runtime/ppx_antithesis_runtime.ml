module Catalog_filter = struct
  (* Returns [None] if [env_var] is unset or contains no prefixes. *)
  let prefixes env_var =
    Option.bind (Sys.getenv_opt env_var) (fun value ->
      match
        String.split_on_char ',' value
        |> List.map String.trim
        |> List.filter (fun s -> not (String.equal s ""))
      with
      | [] -> None
      | prefixes -> Some prefixes)
  ;;

  let include_ = lazy (prefixes "ANTITHESIS_CATALOG_INCLUDE")
  let exclude = lazy (prefixes "ANTITHESIS_CATALOG_EXCLUDE")

  let matches prefixes path =
    List.exists (fun prefix -> String.starts_with ~prefix path) prefixes
  ;;

  let should_catalog ({ pos_fname = path; _ } : Lexing.position) =
    Option.fold (Lazy.force include_) ~none:true ~some:(fun prefixes ->
      matches prefixes path)
    && not
         (Option.fold (Lazy.force exclude) ~none:false ~some:(fun prefixes ->
            matches prefixes path))
  ;;
end

let enabled = Antithesis.enabled

module Assert = struct
  let declare ~location ~assert_type message =
    Antithesis.Assertion.declare
      ~catalog:(Catalog_filter.should_catalog location)
      ~location
      ~assert_type
      message
  ;;

  let run t ~details condition = Antithesis.Assertion.run ~details t condition
end

module Lifecycle = struct
  let setup_complete ~details =
    match details with
    | [] -> Antithesis.Lifecycle.setup_complete ()
    | details -> Antithesis.Lifecycle.setup_complete ~details ()
  ;;

  let send_event ~event_name ~details =
    Antithesis.Lifecycle.send_event ~event_name ~data:details
  ;;
end

module Guidance = struct
  module Numeric = struct
    let declare ~location ~assert_type ~operand_type ~condition message =
      Antithesis.Assertion.Numeric.declare
        ~catalog:(Catalog_filter.should_catalog location)
        ~location
        ~assert_type
        ~operand_type
        ~condition
        message
    ;;

    let run t ~details ~left ~right =
      Antithesis.Assertion.Numeric.run ~details t ~left ~right
    ;;
  end

  module Boolean = struct
    let declare ~location ~semantics message =
      Antithesis.Assertion.Boolean.declare
        ~catalog:(Catalog_filter.should_catalog location)
        ~location
        ~semantics
        message
    ;;

    let run t ~details named_bools =
      Antithesis.Assertion.Boolean.run ~details t named_bools
    ;;
  end
end
