open Ppxlib

let type_constraint expr =
  match expr.pexp_desc with
  | Pexp_constraint (inner, ctyp) -> Some (inner, ctyp)
  | _ -> None
;;

(* ppxlib's AST predates labeled tuples (OCaml 5.4), so it carries them as extension nodes
   in this encoding, which it converts back when it hands the AST to the compiler. *)
let labeled_tuple_type = "ppxlib.migration.ptyp_labeled_tuple_5_4"
let labeled_tuple_pattern = "ppxlib.migration.ppat_labeled_tuple_5_4"

let tuple_types ctyp =
  match ctyp.ptyp_desc with
  | Ptyp_tuple ctyps -> Some (List.map (fun ctyp -> None, ctyp) ctyps)
  | Ptyp_extension ({ txt; _ }, PTyp { ptyp_desc = Ptyp_tuple components; _ })
    when String.equal txt labeled_tuple_type ->
    let component ctyp =
      match ctyp.ptyp_desc with
      | Ptyp_tuple [ { ptyp_desc = Ptyp_var label; _ }; ctyp ] -> Some (Some label, ctyp)
      | Ptyp_tuple [ { ptyp_desc = Ptyp_any; _ }; ctyp ] -> Some (None, ctyp)
      | _ -> None
    in
    let components = List.map component components in
    if List.for_all Option.is_some components
    then Some (List.map Option.get components)
    else None
  | _ -> None
;;

let ppat_tuple ~loc components =
  let open (val Ast_builder.make loc) in
  if List.for_all (fun (label, _) -> Option.is_none label) components
  then ppat_tuple (List.map snd components)
  else
    ppat_extension
      ( { txt = labeled_tuple_pattern; loc }
      , PPat
          ( ppat_tuple
              [ ppat_tuple
                  (List.map
                     (fun (label, pat) ->
                        let label =
                          match label with
                          | Some label -> ppat_var { txt = label; loc }
                          | None -> ppat_any
                        in
                        ppat_tuple [ label; pat ])
                     components)
              ; ppat_var { txt = "closed_"; loc }
              ]
          , None ) )
;;
