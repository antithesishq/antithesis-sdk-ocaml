open! Ppxlib

(* Binding operators: [?] for [Option], [!] for [Result]. *)
let ( let*? ) = Option.bind
let ( let+? ) x f = Option.map f x
let ( let*! ) = Result.bind
let ( let+! ) x f = Result.map f x

(* The [Ok] values in order, or the first [Error]. *)
let result_all results =
  List.fold_right
    (fun result acc ->
       let*! x = result in
       let+! xs = acc in
       x :: xs)
    results
    (Ok [])
;;

(* The longest prefix of [l] satisfying [f], and the rest. *)
let split_while l ~f =
  let rec loop acc = function
    | x :: rest when f x -> loop (x :: acc) rest
    | rest -> List.rev acc, rest
  in
  loop [] l
;;

(* An extension node to wrap around every expanded site, e.g. [debug_assert.debug] so
   that a later ppx can drop them from release builds. *)
module Site_wrapper = struct
  let name = ref None

  let set name' =
    if String.equal name' "" then raise (Arg.Bad "empty extension name");
    name := Some name'
  ;;

  let wrap ~loc expr =
    match !name with
    | None -> expr
    | Some name ->
      let loc = { loc with loc_ghost = true } in
      let open (val Ast_builder.make loc) in
      pexp_extension ({ txt = name; loc }, PStr [ pstr_eval expr [] ])
  ;;
end

module Parse = struct
  let ident_name expr =
    match expr.pexp_desc with
    | Pexp_ident { txt = Lident name; _ } -> Some name
    | _ -> None
  ;;

  let expression_apply expr =
    match expr.pexp_desc with
    | Pexp_apply (fn, args) -> Some (fn, args)
    | _ -> None
  ;;

  let string_constant expr =
    match expr.pexp_desc with
    | Pexp_constant (Pconst_string (string, _, _)) -> Some string
    | _ -> None
  ;;

  let type_constraint = Ppx_compat.type_constraint
end

module Format = struct
  let is_valid_name name =
    String.length name > 0
    && (match name.[0] with
        | 'a' .. 'z' | '_' -> true
        | _ -> false)
    && String.for_all
         (function
           | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' -> true
           | _ -> false)
         name
  ;;

  let default = ref "json"

  let set_default name =
    if not (is_valid_name name)
    then raise (Arg.Bad (Printf.sprintf "invalid Antithesis format name %S" name));
    default := name
  ;;

  (* Attributes that pick a format: [[@json]], [[@yojson]], [[@jsonaf]] and [[@sexp]] for
     the formats [antithesis.format] provides, and [[@antithesis.format name]] for any
     other.
     They can go on a detail's type or value, on the details record, or on a whole
     [[%antithesis...]] site. *)
  module Attrs (Context : sig
      type t

      val context : t Attribute.Context.t
    end) =
  struct
    let builtin =
      List.map
        (fun name ->
           ( name
           , Attribute.declare
               ("antithesis." ^ name)
               Context.context
               Ast_pattern.(pstr nil)
               () ))
        [ "json"; "yojson"; "jsonaf"; "sexp" ]
    ;;

    let generic =
      Attribute.declare
        "antithesis.format"
        Context.context
        Ast_pattern.(single_expr_payload (pexp_ident (lident __) ||| estring __))
        Fun.id
    ;;

    (* Removes the format attributes from [node], returning the format they name, if
       any. *)
    let consume ~loc node =
      let error fmt =
        Printf.ksprintf (fun msg -> Error (Location.Error.make ~loc ~sub:[] msg)) fmt
      in
      let consume_one attr node ~bad_payload =
        match Attribute.consume attr node with
        | exception Location.Error _ -> Error bad_payload
        | result -> Ok result
      in
      let ( let* ) = Result.bind in
      let* node, found =
        List.fold_left
          (fun acc (name, attr) ->
             let* node, found = acc in
             let* result =
               consume_one
                 attr
                 node
                 ~bad_payload:(Printf.sprintf "[@%s] takes no payload" name)
             in
             match result with
             | None -> Ok (node, found)
             | Some (node, ()) -> Ok (node, (name, "[@" ^ name ^ "]") :: found))
          (Ok (node, []))
          builtin
        |> Result.map_error (fun msg -> Location.Error.make ~loc ~sub:[] msg)
      in
      let* result =
        consume_one
          generic
          node
          ~bad_payload:
            "[@antithesis.format] expects a format name, e.g. [@antithesis.format yojson]"
        |> Result.map_error (fun msg -> Location.Error.make ~loc ~sub:[] msg)
      in
      let node, found =
        match result with
        | None -> node, found
        | Some (node, name) -> node, (name, "[@antithesis.format " ^ name ^ "]") :: found
      in
      match List.rev found with
      | [] -> Ok (node, None)
      | [ (name, _) ] ->
        if is_valid_name name
        then Ok (node, Some name)
        else
          error "invalid Antithesis format name %S; expected a lowercase identifier" name
      | found ->
        error
          "conflicting Antithesis formats %s; use only one"
          (String.concat " and " (List.map snd found))
    ;;
  end

  module Core_type_attrs = Attrs (struct
      type t = core_type

      let context = Attribute.Context.core_type
    end)

  module Expression_attrs = Attrs (struct
      type t = expression

      let context = Attribute.Context.expression
    end)
end

(* The converter for the [json] format, built from the type's names: [foo] is converted
   with [json_of_foo], [M.foo] with [M.json_of_foo], type arguments become arguments
   ([int list] gives [json_of_list json_of_int]), tuples become arrays, and labeled tuples
   become objects keyed by their labels. *)
let rec json_converter ctyp =
  let loc = { ctyp.ptyp_loc with loc_ghost = true } in
  let open (val Ast_builder.make loc) in
  match ctyp.ptyp_desc, Ppx_compat.tuple_types ctyp with
  | _, Some components ->
    let labels = List.map fst components in
    let*! converters =
      result_all (List.map (fun (_, ctyp) -> json_converter ctyp) components)
    in
    let names = List.mapi (fun i _ -> Printf.sprintf "ppx_antithesis__%d" i) components in
    let pattern =
      Ppx_compat.ppat_tuple
        ~loc
        (List.map2 (fun label name -> label, pvar name) labels names)
    in
    let converted =
      List.map2
        (fun converter name -> [%expr [%e converter] [%e evar name]])
        converters
        names
    in
    if List.for_all Option.is_none labels
    then
      Ok
        [%expr
          fun [%p pattern] ->
            Antithesis.Json.Serializer.array (fun ppx_antithesis__elements ->
              [%e
                esequence
                  (List.map
                     (fun value ->
                        [%expr
                          Antithesis.Json.Serializer.element
                            [%e value]
                            ppx_antithesis__elements])
                     converted)])]
    else if List.for_all Option.is_some labels
    then
      Ok
        [%expr
          fun [%p pattern] ->
            Antithesis.Json.Serializer.object_ (fun ppx_antithesis__fields ->
              [%e
                esequence
                  (List.map2
                     (fun label value ->
                        [%expr
                          Antithesis.Json.Serializer.field
                            [%e estring (Option.get label)]
                            [%e value]
                            ppx_antithesis__fields])
                     labels
                     converted)])]
    else
      Error
        (Location.Error.make
           ~loc:ctyp.ptyp_loc
           ~sub:[]
           "the json format can't convert a tuple with both labeled and unlabeled \
            components; label all of them, or none")
  | Ptyp_constr ({ txt = (Lident _ | Ldot _) as lid; loc = _ }, args), None ->
    let converter_name =
      match lid with
      | Lident name -> Lident ("json_of_" ^ name)
      | Ldot (path, name) -> Ldot (path, "json_of_" ^ name)
      | Lapply _ -> assert false
    in
    let+! args = result_all (List.map json_converter args) in
    let converter = pexp_ident { txt = converter_name; loc } in
    (match args with
     | [] -> converter
     | args -> pexp_apply converter (List.map (fun arg -> Nolabel, arg) args))
  | _ ->
    Error
      (Location.Error.make
         ~loc:ctyp.ptyp_loc
         ~sub:[]
         (Printf.sprintf
            "the json format can't convert %s; use a named type with a json_of_t \
             function, or another format, e.g. [@sexp]"
            (Stdlib.Format.asprintf "%a" Pprintast.core_type ctyp)))
;;

(* A field of the details record. *)
type detail =
  { key : string loc
  ; value : expression
  ; ctyp : core_type
  ; detail_format : string option (* From an attribute on the field's type or value. *)
  }

let render_detail ~format { key; value; ctyp; detail_format } =
  let loc = { value.pexp_loc with loc_ghost = true } in
  let open (val Ast_builder.make loc) in
  let format = Option.value detail_format ~default:format in
  let format_module = Ldot (Lident "Antithesis_format", String.capitalize_ascii format) in
  (* For [json], built here; otherwise delegated to the user's own deriver, e.g.
     [ppx_yojson_conv] for [[%yojson_of: t]]. *)
  let converter =
    match format with
    | "json" ->
      (match json_converter ctyp with
       | Ok converter -> converter
       | Error err -> pexp_extension (Location.Error.to_extension err))
    | _ -> pexp_extension ({ txt = format ^ "_of"; loc }, PTyp ctyp)
  in
  (* Only the converter is under the open, so [value] is typed in the user's scope. The
     conversion runs here, at the call site, so [value] may be a local value; [serialize]
     only writes the converted value when a record is written. *)
  [%expr
    [%e estring key.txt]
  , [%e pexp_ident { txt = Ldot (format_module, "serialize"); loc }]
      ([%e
         pexp_open
           (open_infos
              ~override:Override
              ~expr:(pmod_ident { txt = Ldot (format_module, "Primitives"); loc }))
           converter]
         [%e value])]
;;

let render_details ~format ~loc details =
  let loc = { loc with loc_ghost = true } in
  let open (val Ast_builder.make loc) in
  elist (List.map (render_detail ~format) details)
;;

(* An extension's payload: the expressions before the details record (e.g. the condition
   and message), the details, and the format a record attribute picks, if any. Every
   extension's payload is [head args...] or a single expression, optionally ending with a
   record of details:

   {[
   [%antithesis.always cond "message" { key : t = expr; other : t }]
   ]} *)
module Payload = struct
  type t =
    { items : expression list
    ; details : detail list
    ; format : string option
    }

  let consume_expression_format expr =
    Format.Expression_attrs.consume ~loc:expr.pexp_loc expr
    |> Result.map_error Location.Error.to_extension
  ;;

  let consume_type_format ctyp =
    Format.Core_type_attrs.consume ~loc:ctyp.ptyp_loc ctyp
    |> Result.map_error Location.Error.to_extension
  ;;

  (* At most one of [a] and [b]; [what] names the places they came from. *)
  let at_most_one ~loc ~what a b =
    match a, b with
    | Some _, Some _ ->
      Error
        (Location.error_extensionf
           ~loc
           "conflicting format attributes on %s; use only one"
           what)
    | Some format, None | None, Some format -> Ok (Some format)
    | None, None -> Ok None
  ;;

  let parse_field (label, expr) =
    let*! key =
      match label.txt with
      | Lident key -> Ok { txt = key; loc = label.loc }
      | _ ->
        Error
          (Location.error_extensionf
             ~loc:label.loc
             "detail keys must be plain names, e.g. { %s : t = expr }"
             (Longident.last_exn label.txt))
    in
    (* [{ k : t = e [@attr] }] puts the attribute on [e], and [{ k = (e : t) [@attr] }] on
       the constraint around it; both are attributes on the value. *)
    let*! expr, outer_format = consume_expression_format expr in
    match Parse.type_constraint expr with
    | None ->
      Error
        (Location.error_extensionf
           ~loc:expr.pexp_loc
           "detail %s needs a type, e.g. { %s : t } or { %s : t = expr }"
           key.txt
           key.txt
           key.txt)
    | Some (value, ctyp) ->
      let*! value, inner_format = consume_expression_format value in
      let*! ctyp, type_format = consume_type_format ctyp in
      let loc = key.loc in
      let*! value_format =
        at_most_one
          ~loc
          ~what:("the value of detail " ^ key.txt)
          outer_format
          inner_format
      in
      let+! detail_format =
        at_most_one
          ~loc
          ~what:("detail " ^ key.txt ^ "'s type and value")
          type_format
          value_format
      in
      { key; value; ctyp; detail_format }
  ;;

  let parse_details record =
    match record.pexp_desc with
    | Pexp_record (_, Some base) ->
      Error
        (Location.error_extensionf
           ~loc:base.pexp_loc
           "the details record can't use [with]; list every detail")
    | Pexp_record (fields, None) ->
      let*! details = result_all (List.map parse_field fields) in
      let rec check_duplicates seen = function
        | [] -> Ok details
        | { key; _ } :: rest ->
          if List.mem key.txt seen
          then
            Error (Location.error_extensionf ~loc:key.loc "duplicate detail %s" key.txt)
          else check_duplicates (key.txt :: seen) rest
      in
      check_duplicates [] details
    | _ -> assert false
  ;;

  let is_record expr =
    match expr.pexp_desc with
    | Pexp_record _ -> true
    | _ -> false
  ;;

  let parse payload =
    match payload with
    | PStr [] -> Ok (Some { items = []; details = []; format = None })
    | PStr [ { pstr_desc = Pstr_eval (expr, _); _ } ] ->
      (* [cond "message" { ... } [@sexp]] puts the attribute on the whole payload. *)
      let*! expr, payload_format = consume_expression_format expr in
      let*! items =
        match expr.pexp_desc with
        | Pexp_apply (head, args) ->
          (match List.find_opt (fun (label, _) -> label <> Nolabel) args with
           | Some (_, arg) ->
             Error
               (Location.error_extensionf
                  ~loc:arg.pexp_loc
                  "details are written as a record at the end, e.g. { key : t = expr }")
           | None -> Ok (head :: List.map snd args))
        | _ -> Ok [ expr ]
      in
      (match List.rev items with
       | last :: rest when is_record last ->
         let*! record, record_format = consume_expression_format last in
         let*! format =
           at_most_one
             ~loc:last.pexp_loc
             ~what:"the details record"
             payload_format
             record_format
         in
         let+! details = parse_details record in
         Some { items = List.rev rest; details; format }
       | _ -> Ok (Some { items; details = []; format = payload_format }))
    | _ -> Ok None
  ;;
end

(* Construct an expression of type [Lexing.position] from a ppxlib [Location.t]. Dune
   passes filenames relative to the workspace root, which is what Antithesis shows. *)
(* Applied to the file name in every catalogued location. Identity by default; a build
   that passes file names relative to their own directory can set it to make them
   relative to the project root. *)
module File_name = struct
  let transform = ref (fun file_name -> file_name)
  let set_transform f = transform := f
end

let location_expr ~loc (position : Location.t) =
  let loc = { loc with loc_ghost = true } in
  let lex_position = position.loc_start in
  let open (val Ast_builder.make loc) in
  [%expr
    { Stdlib.Lexing.pos_fname = [%e estring (!File_name.transform lex_position.pos_fname)]
    ; pos_lnum = [%e eint lex_position.pos_lnum]
    ; pos_bol = [%e eint lex_position.pos_bol]
    ; pos_cnum = [%e eint lex_position.pos_cnum]
    }]
;;

(* A bare constructor, resolved by type-directed disambiguation. Constructors only appear
   in the catalog module, which disables the warnings that would cause (40-42). *)
let make_constructor_expr constructor_name t ~loc =
  let loc = { loc with loc_ghost = true } in
  let open (val Ast_builder.make loc) in
  pexp_construct { txt = Lident (constructor_name t); loc } None
;;

(* What each assertion site expands to: a top-level declaration, and an inline call that
   refers to the declared value. *)
type rewrite =
  { assertion_decl : expression
  ; runtime_call : assertion:expression -> expression
  }

(* Different categories of antithesis assertion. *)
module Kind = struct
  (* Parses [payload] and matches its items against [f], which returns [None] when they
     don't have the expected shape. [usage] lists the accepted forms, as what follows the
     extension name. Returns [f]'s result and the rendered details. *)
  let parse_payload payload ~format ~loc ~name ~usage f =
    let usage_error () =
      Error
        (Location.error_extensionf
           ~loc
           "expected %s"
           (String.concat " or " (List.map (Printf.sprintf "[%%%s%s]" name) usage)))
    in
    match Payload.parse payload with
    | Error _ as error -> error
    | Ok None -> usage_error ()
    | Ok (Some { items; details; format = record_format }) ->
      (match f items with
       | None -> usage_error ()
       | Some result ->
         let*! result = result in
         let format = Option.value record_format ~default:format in
         Ok (result, render_details ~format ~loc details))
  ;;

  module Event = struct
    let construct_call payload ~format ~loc ~name =
      let ghost_loc = { loc with loc_ghost = true } in
      let open (val Ast_builder.make ghost_loc) in
      let+! event_name, details =
        parse_payload
          payload
          ~format
          ~loc
          ~name
          ~usage:[ " \"event_name\""; " \"event_name\" { details }" ]
          (function
          | [ name_expr ] -> Option.map Result.ok (Parse.string_constant name_expr)
          | _ -> None)
      in
      [%expr
        Ppx_antithesis_runtime.Lifecycle.send_event
          ~event_name:[%e estring event_name]
          ~details:[%e details]]
    ;;
  end

  module Setup_complete = struct
    let construct_call payload ~format ~loc ~name =
      let ghost_loc = { loc with loc_ghost = true } in
      let open (val Ast_builder.make ghost_loc) in
      let+! (), details =
        parse_payload payload ~format ~loc ~name ~usage:[ ""; " { details }" ] (function
          | [] -> Some (Ok ())
          | _ -> None)
      in
      [%expr Ppx_antithesis_runtime.Lifecycle.setup_complete ~details:[%e details]]
    ;;
  end

  module With_declaration = struct
    module Assertion = struct
      module With_user_condition = struct
        type t =
          | Always
          | Always_or_unreachable
          | Sometimes
      end

      module Without_user_condition = struct
        type t =
          | Reachable
          | Unreachable

        let hardcoded_condition_expr t ~loc =
          let loc = { loc with loc_ghost = true } in
          let open (val Ast_builder.make loc) in
          match t with
          | Reachable -> ebool true
          | Unreachable -> ebool false
        ;;
      end

      type t =
        | With_user_condition of With_user_condition.t
        | Without_user_condition of Without_user_condition.t

      let constructor_name = function
        | With_user_condition Always -> "Always"
        | With_user_condition Always_or_unreachable -> "Always_or_unreachable"
        | With_user_condition Sometimes -> "Sometimes"
        | Without_user_condition Reachable -> "Reachable"
        | Without_user_condition Unreachable -> "Unreachable"
      ;;

      let constructor_expr = make_constructor_expr constructor_name

      (* For assertions with a user condition (always, sometimes, always_or_unreachable):
         [condition "message" { details }]

         For assertions without (reachable, unreachable): ["message" { details }] *)
      let parse_payload t payload ~format ~loc ~name =
        match t with
        | With_user_condition _ ->
          parse_payload
            payload
            ~format
            ~loc
            ~name
            ~usage:[ " condition \"message\""; " condition \"message\" { details }" ]
            (function
            | [ condition; message ] ->
              Option.map
                (fun message -> Ok (condition, message))
                (Parse.string_constant message)
            | _ -> None)
        | Without_user_condition kind ->
          parse_payload
            payload
            ~format
            ~loc
            ~name
            ~usage:[ " \"message\""; " \"message\" { details }" ]
            (function
            | [ message ] ->
              Option.map
                (fun message ->
                   Ok (Without_user_condition.hardcoded_condition_expr kind ~loc, message))
                (Parse.string_constant message)
            | _ -> None)
      ;;

      let assertion_decl t ~message ~orig_loc =
        let ghost_loc = { orig_loc with loc_ghost = true } in
        let open (val Ast_builder.make ghost_loc) in
        [%expr
          Ppx_antithesis_runtime.Assert.declare
            ~location:[%e location_expr ~loc orig_loc]
            ~assert_type:[%e constructor_expr t ~loc]
            [%e estring message]]
      ;;

      let construct_call t payload ~format ~loc ~name =
        let ghost_loc = { loc with loc_ghost = true } in
        let open (val Ast_builder.make ghost_loc) in
        let+! (condition_expr, message), details =
          parse_payload t payload ~format ~loc ~name
        in
        { assertion_decl = assertion_decl t ~message ~orig_loc:loc
        ; runtime_call =
            (fun ~assertion ->
              [%expr
                Ppx_antithesis_runtime.Assert.run
                  [%e assertion]
                  ~details:[%e details]
                  [%e condition_expr]])
        }
      ;;
    end

    module Guidance = struct
      module Numeric = struct
        type t =
          | Always
          | Sometimes

        let constructor_name = function
          | Always -> "Always"
          | Sometimes -> "Sometimes"
        ;;

        let constructor_expr = make_constructor_expr constructor_name

        (* Parses expressions that should look like:

           [%antithesis.guidance.always ((exp1 : typ) < exp2) "message" { details }]
        *)
        let parse_payload payload ~format ~loc ~name =
          let missing_type_annotation_error left =
            Error
              (Location.error_extensionf
                 ~loc:left.pexp_loc
                 "%s"
                 "the left-hand side of an Antithesis guidance comparison must have an \
                  explicit [int] or [float] type annotation, e.g. [((x : int) < y)]")
          in
          parse_payload
            payload
            ~format
            ~loc
            ~name
            ~usage:
              [ " ((a : t) comp b) \"message\""
              ; " ((a : t) comp b) \"message\" { details }"
              ]
            (function
            | [ comparison; message ] ->
              let*? message = Parse.string_constant message in
              let*? condition, operands = Parse.expression_apply comparison in
              (match operands with
               | [ (Nolabel, left); (Nolabel, right) ] ->
                 (match Parse.type_constraint left with
                  | Some (left, typ) -> Some (Ok (condition, typ, left, right, message))
                  | None -> Some (missing_type_annotation_error left))
               | _ -> None)
            | _ -> None)
        ;;

        module Operand_type = struct
          type t =
            | Int
            | Float

          let of_core_type (core_type : core_type) =
            let error () =
              Error
                (Location.error_extensionf
                   ~loc:core_type.ptyp_loc
                   "the Antithesis guidance ppx only supports [int] and [float]; if more \
                    types would be useful, please talk to the Antithesis ppx devs")
            in
            let*! type_name =
              match core_type.ptyp_desc with
              | Ptyp_constr (type_name_loc, []) -> Ok type_name_loc.txt
              | _ -> error ()
            in
            match type_name with
            | Lident "int" -> Ok Int
            | Lident "float" -> Ok Float
            | _ -> error ()
          ;;

          let constructor_name = function
            | Int -> "Int"
            | Float -> "Float"
          ;;

          let constructor_expr = make_constructor_expr constructor_name
        end

        module Condition = struct
          type t =
            | GT
            | GTE
            | LT
            | LTE

          let of_expr expr =
            match Parse.ident_name expr with
            | Some ">" -> Ok GT
            | Some ">=" -> Ok GTE
            | Some "<" -> Ok LT
            | Some "<=" -> Ok LTE
            | _ ->
              Error
                (Location.error_extensionf
                   ~loc:expr.pexp_loc
                   "expected a comparison operator: >, >=, <, or <=")
          ;;

          let constructor_name = function
            | GT -> "GT"
            | GTE -> "GTE"
            | LT -> "LT"
            | LTE -> "LTE"
          ;;

          let constructor_expr = make_constructor_expr constructor_name
        end

        let assertion_decl t ~message ~orig_loc ~operand_type ~condition =
          let ghost_loc = { orig_loc with loc_ghost = true } in
          let open (val Ast_builder.make ghost_loc) in
          [%expr
            Ppx_antithesis_runtime.Guidance.Numeric.declare
              ~location:[%e location_expr ~loc orig_loc]
              ~assert_type:[%e constructor_expr t ~loc]
              ~operand_type:[%e Operand_type.constructor_expr operand_type ~loc]
              ~condition:[%e Condition.constructor_expr condition ~loc]
              [%e estring message]]
        ;;

        let construct_call t payload ~format ~loc ~name =
          let ghost_loc = { loc with loc_ghost = true } in
          let open (val Ast_builder.make ghost_loc) in
          let*! (condition, typ, left, right, message), details =
            parse_payload payload ~format ~loc ~name
          in
          let*! operand_type = Operand_type.of_core_type typ in
          let+! condition = Condition.of_expr condition in
          { assertion_decl =
              assertion_decl t ~message ~orig_loc:loc ~operand_type ~condition
          ; runtime_call =
              (fun ~assertion ->
                [%expr
                  Ppx_antithesis_runtime.Guidance.Numeric.run
                    [%e assertion]
                    ~details:[%e details]
                    ~left:[%e left]
                    ~right:[%e right]])
          }
        ;;
      end

      module Boolean = struct
        type t =
          | Always_some
          | Sometimes_all

        let constructor_name = function
          | Always_some -> "Always_some"
          | Sometimes_all -> "Sometimes_all"
        ;;

        let constructor_expr = make_constructor_expr constructor_name

        (* Parses expressions that should look like:

           [%antithesis.guidance.always_some { bool1; bool2 = 1 < 5 } "message" { details }]
        *)
        let parse_payload payload ~format ~loc ~name =
          let usage = " { bool1; bool2 = 1 < 5 } \"message\"" in
          parse_payload
            payload
            ~format
            ~loc
            ~name
            ~usage:[ usage; usage ^ " { details }" ]
            (function
              | [ { pexp_desc = Pexp_record (bool_fields, None); _ }; message ] ->
                let+? message = Parse.string_constant message in
                let+! named_bools =
                  List.map
                    (fun (label, expr) ->
                       match label.txt with
                       | Lident label -> Ok (label, expr)
                       | _ ->
                         Error
                           (Location.error_extensionf
                              ~loc:label.loc
                              "expected a plain name, e.g. { %s = ... }"
                              (Longident.last_exn label.txt)))
                    bool_fields
                  |> result_all
                in
                named_bools, message
              | _ -> None)
        ;;

        let assertion_decl t ~message ~orig_loc =
          let ghost_loc = { orig_loc with loc_ghost = true } in
          let open (val Ast_builder.make ghost_loc) in
          [%expr
            Ppx_antithesis_runtime.Guidance.Boolean.declare
              ~location:[%e location_expr ~loc orig_loc]
              ~semantics:[%e constructor_expr t ~loc]
              [%e estring message]]
        ;;

        let construct_call t payload ~format ~loc ~name =
          let ghost_loc = { loc with loc_ghost = true } in
          let open (val Ast_builder.make ghost_loc) in
          let+! (named_bools, message), details =
            parse_payload payload ~format ~loc ~name
          in
          let named_bools =
            List.map
              (fun (label, expr) -> [%expr [%e estring label], [%e expr]])
              named_bools
          in
          { assertion_decl = assertion_decl t ~message ~orig_loc:loc
          ; runtime_call =
              (fun ~assertion ->
                [%expr
                  Ppx_antithesis_runtime.Guidance.Boolean.run
                    [%e assertion]
                    ~details:[%e details]
                    [%e elist named_bools]])
          }
        ;;
      end

      type t =
        | Numeric of Numeric.t
        | Boolean of Boolean.t
    end

    type t =
      | Assertion of Assertion.t
      | Guidance of Guidance.t
  end

  type t =
    | With_declaration of With_declaration.t
    | Event
    | Setup_complete

  let of_extension_name = function
    | "antithesis.event" -> Some Event
    | "antithesis.setup_complete" -> Some Setup_complete
    | "antithesis.always" ->
      Some (With_declaration (Assertion (With_user_condition Always)))
    | "antithesis.always_or_unreachable" ->
      Some (With_declaration (Assertion (With_user_condition Always_or_unreachable)))
    | "antithesis.sometimes" ->
      Some (With_declaration (Assertion (With_user_condition Sometimes)))
    | "antithesis.reachable" ->
      Some (With_declaration (Assertion (Without_user_condition Reachable)))
    | "antithesis.unreachable" ->
      Some (With_declaration (Assertion (Without_user_condition Unreachable)))
    | "antithesis.guidance.always" -> Some (With_declaration (Guidance (Numeric Always)))
    | "antithesis.guidance.sometimes" ->
      Some (With_declaration (Guidance (Numeric Sometimes)))
    | "antithesis.guidance.always_some" ->
      Some (With_declaration (Guidance (Boolean Always_some)))
    | "antithesis.guidance.sometimes_all" ->
      Some (With_declaration (Guidance (Boolean Sometimes_all)))
    | _ -> None
  ;;
end

let assertion_name id = "assertion_" ^ Int.to_string id

let assertion_expr ~loc id =
  let loc = { loc with loc_ghost = true } in
  let open (val Ast_builder.make loc) in
  pexp_ident
    { loc; txt = Ldot (Lident "Ppx_antithesis__assertion_catalog", assertion_name id) }
;;

class traversal =
  object (self)
    inherit Ast_traverse.map_with_expansion_context_and_errors as super
    val declarations : (int * expression) Queue.t = Queue.create ()
    method private declarations = List.of_seq (Queue.to_seq declarations)

    (* Generate the top-level [open struct] that declares all collected assertion values.

       {[
         open struct
           module Ppx_antithesis__assertion_catalog = struct
             [@@@ocaml.warning "-40-41-42"]

             let assertion_0 = declare ...
             let assertion_1 = declare ...
           end
         end
       ]} *)
    method header ~loc =
      let loc = { loc with loc_ghost = true } in
      let open (val Ast_builder.make loc) in
      let assertions_module =
        pmod_structure
          ([%stri [@@@ocaml.warning "-40-41-42"]]
           :: List.map
                (fun (id, decl_expr) ->
                   pstr_value
                     Nonrecursive
                     [ value_binding ~pat:(pvar (assertion_name id)) ~expr:decl_expr ])
                self#declarations)
      in
      (* Using double underscores in the module name here causes merlin to ignore the
         module in autocomplete. *)
      [%str
        open struct
          module Ppx_antithesis__assertion_catalog = [%m assertions_module]
        end]

    method
      private rewrite_assertion
      ~(kind : Kind.With_declaration.t)
      ~name
      ~format
      ~loc
      payload =
      let ghost_loc = { loc with loc_ghost = true } in
      let open (val Ast_builder.make ghost_loc) in
      let call_or_error =
        match kind with
        | Assertion kind ->
          Kind.With_declaration.Assertion.construct_call kind payload ~format ~loc ~name
        | Guidance (Numeric kind) ->
          Kind.With_declaration.Guidance.Numeric.construct_call
            kind
            payload
            ~format
            ~loc
            ~name
        | Guidance (Boolean kind) ->
          Kind.With_declaration.Guidance.Boolean.construct_call
            kind
            payload
            ~format
            ~loc
            ~name
      in
      match call_or_error with
      | Error err -> pexp_extension err
      | Ok { assertion_decl; runtime_call } ->
        let id = Queue.length declarations in
        Queue.add (id, assertion_decl) declarations;
        let assertion = assertion_expr ~loc id in
        Site_wrapper.wrap
          ~loc
          [%expr if Ppx_antithesis_runtime.enabled then [%e runtime_call ~assertion]]

    method private rewrite_lifecycle call =
      let ghost_loc = { call.pexp_loc with loc_ghost = true } in
      let open (val Ast_builder.make ghost_loc) in
      Site_wrapper.wrap
        ~loc:ghost_loc
        [%expr if Ppx_antithesis_runtime.enabled then [%e call]]

    method private rewrite_event ~name ~format ~loc payload =
      match Kind.Event.construct_call payload ~format ~loc ~name with
      | Ok call -> self#rewrite_lifecycle call
      | Error err -> Ast_builder.Default.pexp_extension ~loc err

    method private rewrite_setup_complete ~name ~format ~loc payload =
      match Kind.Setup_complete.construct_call payload ~format ~loc ~name with
      | Ok call -> self#rewrite_lifecycle call
      | Error err -> Ast_builder.Default.pexp_extension ~loc err

    method! expression ctx expr =
      match expr.pexp_desc with
      | Pexp_extension ({ txt = name; _ }, payload) ->
        (match Kind.of_extension_name name with
         | None -> super#expression ctx expr
         | Some kind ->
           let loc = expr.pexp_loc in
           (match Format.Expression_attrs.consume ~loc expr with
            | Error err ->
              let open (val Ast_builder.make { loc with loc_ghost = true }) in
              pexp_extension (Location.Error.to_extension err), []
            | Ok (_, site_format) ->
              let format = Option.value site_format ~default:!Format.default in
              (match kind with
               | With_declaration kind ->
                 self#rewrite_assertion ~kind ~name ~format ~loc payload, []
               | Event -> self#rewrite_event ~name ~format ~loc payload, []
               | Setup_complete ->
                 self#rewrite_setup_complete ~name ~format ~loc payload, [])))
      | _ -> super#expression ctx expr
  end

let driver expansion_context str =
  let attrs, str =
    split_while str ~f:(function
      | { pstr_desc = Pstr_attribute _; _ } -> true
      | _ -> false)
  in
  let loc = Location.in_file (Expansion_context.Base.input_name expansion_context) in
  let open (val Ast_builder.make loc) in
  let traversal = new traversal in
  match traversal#structure expansion_context str with
  | str, [] -> attrs @ traversal#header ~loc @ str
  | _, errs ->
    attrs
    @ List.map (fun err -> pstr_extension (Location.Error.to_extension err) []) errs
    @ str
;;
